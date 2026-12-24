// Mon cahier d'écriture : le jeu. Les modèles sont dans modeles.js ; ici la page Seyès, l'encre, le regard porté sur le geste
// (point de départ, sens, forme, lignes), les étapes et le carnet. Rien ne sort de l'appareil.
(function () {
  'use strict';
  var M = window.Modeles, PAS = M.PAS;
  function $(id) { return document.getElementById(id); }
  var CLE = 'cahier-ecriture', CALME = !!(window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches);
  var FEUTRES = ['#e2574c', '#f0902a', '#2fa36b', '#3f8fd6', '#8a5bd0', '#d9488f'], PLUME = '#1f2f9c';

  // ---------- ce qu'on garde (dans ce navigateur seulement) ----------
  // Une sauvegarde abîmée (JSON coupé, valeurs absurdes, vieille version) ne doit jamais casser le jeu : on ne reprend que
  // ce qui a la bonne forme, page par page, et on réécrit aussitôt une sauvegarde saine.
  function objet(v) { return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; }
  function entier(v, max) { return typeof v === 'number' && isFinite(v) && v >= 1 ? Math.min(max, Math.floor(v)) : 0; }
  function belle(o) {                    // une écriture du carnet : des traits (listes de x, y), une note, une couleur, une phase
    if (!o || typeof o !== 'object' || !Array.isArray(o.t) || !o.t.length || o.t.length > 80) return null;
    var t = [], i, k, tr;
    for (i = 0; i < o.t.length; i++) {
      tr = o.t[i]; if (!Array.isArray(tr) || tr.length < 2 || tr.length % 2 || tr.length > 6000) return null;
      for (k = 0; k < tr.length; k++) if (typeof tr[k] !== 'number' || !isFinite(tr[k]) || Math.abs(tr[k]) > 20000) return null;
      t.push(tr);
    }
    return { t: t, e: Math.max(1, entier(o.e, 3)), c: typeof o.c === 'string' && /^#[0-9a-f]{3,8}$/i.test(o.c) ? o.c : PLUME, p: NOM_PHASE[o.p] ? o.p : 'pointille', r: entier(o.r, 4) };
  }
  function saine(lu) {
    lu = objet(lu);
    var e = { son: lu.son !== false, main: lu.main === 'g' ? 'g' : 'd', prenom: propre(typeof lu.prenom === 'string' ? lu.prenom : ''), fait: {}, cours: {}, ecrit: {}, carnet: {} };
    ['3', '4', '7', '9'].forEach(function (a) {      // 3 et 9 : les toutes premières pages et les grandes pages, gardées à part
      var f = objet(objet(lu.fait)[a]), c = objet(objet(lu.cours)[a]), ec = objet(objet(lu.ecrit)[a]), ca = objet(objet(lu.carnet)[a]), ids = {}, n;
      e.fait[a] = {}; e.cours[a] = {}; e.ecrit[a] = {}; e.carnet[a] = {};
      M.ETAPES[a].forEach(function (et) {
        ids[et.id] = 1;
        if ((n = entier(f[et.id], 9999))) e.fait[a][et.id] = n;
        if ((n = entier(c[et.id], 99))) e.cours[a][et.id] = n;
        if ((n = entier(ec[et.id], 99))) e.ecrit[a][et.id] = n;
      });
      Object.keys(ca).slice(0, 400).forEach(function (k) { var o = k.length < 60 && ids[k.split('/')[0]] && belle(ca[k]); if (o) e.carnet[a][k] = o; });
    });
    return e;
  }
  var NOM_PHASE = { pointille: 'Je repasse', cote: 'Je copie', memoire: 'Tout seul', dictee: 'J’écoute, j’écris', question: 'Je réfléchis', copie: 'Je lis, je cache' };
  var etat = saine(null);
  function garde() { try { localStorage.setItem(CLE, JSON.stringify(etat)); } catch (e) { } }
  (function () {
    var brut = null;
    try { brut = localStorage.getItem(CLE); if (brut !== null) etat = saine(JSON.parse(brut)); } catch (e) { etat = saine(null); }
    if (brut !== null && JSON.stringify(etat) !== brut) garde();
  })();

  // ---------- le niveau du joueur ----------
  // Sans joueur, rien ne change : deux séries. Avec un joueur, son niveau (Joueurs.difficulte(), qui se lit comme un âge) ouvre aussi les toutes
  // premières pages (petits.js) et les grandes pages (grands.js), et dit par quelle page commencer.
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function petit() { return age === '3' || age === '4'; }
  function parle() { var j = joueur(); return petit() || !!j && +j.age < 6; }      // un petit qui a un haut niveau ne sait pas forcément lire : tout lui est dit
  function commence(a) { return Object.keys(etat.fait[a]).length + Object.keys(etat.cours[a]).length > 0; }
  function fini7() { return M.ETAPES['7'].every(function (e) { return e.prenom || etat.fait['7'][e.id]; }); }
  function grandes() { return !!joueur() && (cran() >= 8.8 || fini7() || commence('9') && cran() >= 8.2); }
  function porte(a) { return a === '4' && joueur() && cran() < 4 ? '3' : a === '7' && grandes() ? '9' : a; }
  function autreSerie() {                // le bouton discret : la série d'avant, ou celle d'après quand elle est ouverte
    if (!joueur()) return null;
    return age === '9' ? ['7', 'Les pages d’avant'] : age === '3' ? ['4', 'Les pages d’après'] : age === '7' ? (grandes() || commence('9') ? ['9', 'Les grandes pages'] : null) : cran() < 5 || commence('3') ? ['3', 'Les pages d’avant'] : null;
  }
  function avanceDe(a) {                 // combien de pages de cette série sont ouvertes d'avance : le moteur garde un seul compte par porte, on lui donne donc les deux séries à la suite
    if (!joueur() || !JR.avance) return 0;
    var bas = petit() ? '3' : '7', haut = petit() ? '4' : '9', n = JR.avance(M.NIVEAUX[bas].concat(M.NIVEAUX[haut])), l = M.NIVEAUX[bas].length;
    return a === bas ? Math.min(n, l - 1) : Math.max(0, n - l);
  }

  // ---------- sons doux ----------
  var ctx = null, sortie = null, frotte = null;
  function audio() {
    if (ctx && ctx.state === 'suspended') ctx.resume();
    if (ctx || !etat.son) return;
    var A = window.AudioContext || window.webkitAudioContext; if (!A) return;
    try {
      ctx = new A(); sortie = ctx.createGain(); sortie.gain.value = 0.45; sortie.connect(ctx.destination);
      var n = ctx.sampleRate, tampon = ctx.createBuffer(1, n, n), d = tampon.getChannelData(0), i; for (i = 0; i < n; i++) d[i] = Math.random() * 2 - 1;
      var src = ctx.createBufferSource(), f = ctx.createBiquadFilter(); src.buffer = tampon; src.loop = true; f.type = 'bandpass'; f.frequency.value = 3200; f.Q.value = 0.5;
      frotte = ctx.createGain(); frotte.gain.value = 0; src.connect(f); f.connect(frotte); frotte.connect(sortie); src.start();
    } catch (e) { ctx = null; }
  }
  function note(f, quand, duree, vol, type) {
    if (!ctx || !etat.son) return;
    var o = ctx.createOscillator(), g = ctx.createGain(), t = ctx.currentTime + (quand || 0);
    o.type = type || 'sine'; o.frequency.value = f; g.gain.setValueAtTime(0, t); g.gain.linearRampToValueAtTime(vol || 0.2, t + 0.02); g.gain.exponentialRampToValueAtTime(0.001, t + duree);
    o.connect(g); g.connect(sortie); o.start(t); o.stop(t + duree + 0.05);
  }
  function crayon(v) { if (frotte && ctx) frotte.gain.setTargetAtTime(etat.son ? Math.min(0.12, v) : 0, ctx.currentTime, 0.04); }
  var SON = {
    trait: function (i) { note([523, 587, 659, 698, 784, 880][i % 6], 0, 0.3, 0.16, 'triangle'); },
    suite: function () { note(620, 0, 0.16, 0.1, 'triangle'); },
    doux: function () { note(330, 0, 0.22, 0.1, 'sine'); note(294, 0.1, 0.28, 0.09, 'sine'); },
    bravo: function () { [523, 659, 784, 1047].forEach(function (f, i) { note(f, i * 0.09, 0.45, 0.17, 'triangle'); }); },
    fete: function () { [523, 659, 784, 659, 784, 1047, 1319].forEach(function (f, i) { note(f, 0.3 + i * 0.12, 0.55, 0.16, 'triangle'); }); },
    clic: function () { note(740, 0, 0.09, 0.08, 'triangle'); }
  };
  // La voix : française, ou rien. voix = la voix française trouvée ; muet = l'appareil a des voix, mais aucune française
  // (on ne fait pas lire du français par une voix anglaise). Tant que la liste est vide (elle arrive parfois plus tard, ou
  // jamais), on essaie quand même en demandant du français, et on regarde si la parole démarre vraiment.
  var voix = null, muet = false, nParole = 0;
  function chercheVoix() {
    voix = null; muet = false;
    try {
      var l = speechSynthesis.getVoices() || [], i;
      for (i = 0; i < l.length; i++) if (/^fr/i.test(l[i].lang || '') && (!voix || (/^fr[-_]FR/i.test(l[i].lang) && !/^fr[-_]FR/i.test(voix.lang)))) voix = l[i];
      muet = l.length > 0 && !voix;
    } catch (e) { voix = null; }
  }
  if (window.speechSynthesis) { chercheVoix(); try { speechSynthesis.addEventListener('voiceschanged', chercheVoix); } catch (e) { } }
  // dit le texte ; « sinon » est appelé si rien ne peut être dit (son coupé, pas de voix, parole qui ne démarre pas)
  function dis(txt, sinon) {
    var moi = ++nParole, parti = false;
    function secours() { if (sinon && moi === nParole && !parti) { parti = true; sinon(); } }
    if (!etat.son || !txt || !window.speechSynthesis || !window.SpeechSynthesisUtterance || muet) return secours();
    try {
      speechSynthesis.cancel(); var u = new SpeechSynthesisUtterance(txt); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.88;
      u.onstart = function () { parti = true; }; u.onerror = secours;
      speechSynthesis.speak(u); if (sinon) setTimeout(secours, 1500);
    } catch (e) { secours(); }
  }
  function tais() { try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { } }
  window.addEventListener('pagehide', tais); document.addEventListener('visibilitychange', function () { if (document.hidden) tais(); });   // la voix se tait quand on quitte
  function majSon() { $('son').setAttribute('aria-pressed', etat.son ? 'false' : 'true'); $('son').setAttribute('aria-label', etat.son ? 'Couper le son' : 'Remettre le son'); }
  $('son').addEventListener('click', function () { etat.son = !etat.son; garde(); majSon(); if (etat.son) { audio(); SON.clic(); } else { crayon(0); try { if (window.speechSynthesis) speechSynthesis.cancel(); } catch (e) { } } });
  majSon();
  document.addEventListener('visibilitychange', function () {      // onglet caché : ni voix ni son ; au retour, le son se rouvre
    if (document.hidden) { crayon(0); if (window.speechSynthesis) speechSynthesis.cancel(); if (ctx && ctx.state === 'running') ctx.suspend(); } else if (ctx && ctx.state === 'suspended') ctx.resume();
  });

  // ---------- petits dessins ----------
  function ligne(t) { return t.map(function (p) { return p.x.toFixed(1) + ' ' + p.y.toFixed(1); }).join('L'); }
  function seyesMini(x0, x1, haut, bas) {
    var s = '', y;
    for (y = Math.ceil(haut / 100) * 100; y <= bas; y += 100) s += '<line class="' + (y % 400 === 0 ? 'sb' : 'sf') + '" x1="' + x0 + '" x2="' + x1 + '" y1="' + y + '" y2="' + y + '"/>';
    return s;
  }
  // une vignette : le modèle (ou ce que l'enfant a écrit, « traces » : listes de x,y) sur ses lignes
  function mini(f, traces, couleur, cls) {
    var m = 34, cur = f.genre === 'cur', haut = Math.min(f.haut, cur ? -300 : -300) - 30, bas = Math.max(f.bas, cur ? 100 : 0) + 30, ep = cur ? 11 : 17;
    if (f.genre === 'geste') { haut = -330; bas = 30; ep = 20; }
    var s = '<svg class="mini ' + (cls || '') + '" viewBox="' + (-m) + ' ' + haut + ' ' + (f.l + 2 * m) + ' ' + (bas - haut) + '" aria-hidden="true">' + seyesMini(-m, f.l + m, haut, bas);
    if (f.decor && !traces) s += '<g opacity=".55">' + f.decor + '</g>';
    if (traces) {
      traces.forEach(function (t, i) {
        var d = 'M', k; for (k = 0; k < t.length; k += 2) d += (k ? 'L' : '') + t[k] + ' ' + t[k + 1];
        if (t.length <= 2) d += 'l0.1 0';
        s += '<path class="e" pathLength="1" style="animation-delay:' + (i * 0.2) + 's" stroke="' + couleur + '" stroke-width="' + ep + '" d="' + d + '"/>';
      });
    } else f.traits.forEach(function (t) { s += t.pts.length < 2 ? '<circle class="mp" cx="' + t.pts[0].x + '" cy="' + t.pts[0].y + '" r="' + ep * 0.6 + '"/>' : '<path class="m" stroke-width="' + ep + '" d="M' + ligne(t.pts) + '"/>'; });
    return s + '</svg>';
  }
  (function titre() {
    var el = $('titre');                 // « d'écriture », écrit avec nos lettres ; l'apostrophe est posée à part
    var m = M.mot('d'), m2 = M.mot('écriture'), dx = m.l + 34, s = '', k = 0;
    function pose(mm, ox) { mm.traits.forEach(function (tr) { s += tr.pts.length < 2 ? '<circle cx="' + (tr.pts[0].x + ox) + '" cy="' + tr.pts[0].y + '" r="8" style="animation-delay:' + (2 + k * 0.1) + 's"/>' : '<path pathLength="1" style="animation-delay:' + (0.2 + k * 0.5) + 's" d="M' + ligne(tr.pts.map(function (p) { return { x: p.x + ox, y: p.y }; })) + '"/>'; k++; }); }
    pose(m, 0); s += '<path pathLength="1" style="animation-delay:.6s" d="M' + (m.l + 16) + ' -212 C' + (m.l + 22) + ' -196 ' + (m.l + 18) + ' -182 ' + (m.l + 8) + ' -170"/>'; pose(m2, dx);
    el.setAttribute('viewBox', '-12 -240 ' + (dx + m2.l + 24) + ' 280'); el.innerHTML = s;
    var l7 = M.mot('le'), s7 = '';
    l7.traits.forEach(function (tr) { s7 += '<path d="M' + ligne(tr.pts) + '" fill="none" stroke="#1f2f9c" stroke-width="13" stroke-linecap="round" stroke-linejoin="round"/>'; });
    $('logo7').setAttribute('viewBox', '-60 -330 ' + (l7.l + 120) + ' 370'); $('logo7').innerHTML = '<path d="M-60 0H' + (l7.l + 60) + '" stroke="#aab4ee" stroke-width="6"/><path d="M-60 -100H' + (l7.l + 60) + 'M-60 -200H' + (l7.l + 60) + 'M-60 -300H' + (l7.l + 60) + '" stroke="#d5daf7" stroke-width="3"/>' + s7;
  })();

  // ---------- écrans ----------
  var age = null, etape = null, liste = [], rang = 0, iPhase = 0, F = null, ecrits = [], minuterie = 0;
  function ecran(nom) {
    document.body.dataset.ecran = nom;
    ['accueil', 'sommaire', 'ecrire', 'fin', 'carnet', 'prenom'].forEach(function (s) { $(s).hidden = s !== nom; });
    $('maison').hidden = nom === 'accueil'; $('reecouter').hidden = nom !== 'sommaire' || !parle() || !window.speechSynthesis;
    stopDemo(); crayon(0); clearTimeout(minuterie); if (window.speechSynthesis && nom !== 'ecrire') { try { speechSynthesis.cancel(); } catch (e) { } }
    if (nom !== 'ecrire') { $('perles').innerHTML = ''; window.scrollTo(0, 0); }
  }
  $('maison').addEventListener('click', function () {
    var e = document.body.dataset.ecran; audio(); SON.clic();
    if (e === 'sommaire') accueil(); else sommaire();
  });
  function consigne(t, sous) { $('consigne').innerHTML = '<b>' + t + '</b>' + (sous ? '<small>' + sous + '</small>' : ''); }
  function majMain() {
    document.body.dataset.main = etat.main;
    [].forEach.call(document.querySelectorAll('.mainB'), function (b) { b.setAttribute('aria-pressed', b.dataset.main === etat.main ? 'true' : 'false'); });
  }
  [].forEach.call(document.querySelectorAll('.mainB'), function (b) { b.addEventListener('click', function () { audio(); SON.clic(); etat.main = b.dataset.main; garde(); majMain(); }); });
  function accueil() { ecran('accueil'); consigne('Mon cahier d’écriture'); $('etiqPrenom').textContent = etat.prenom || ''; majMain(); }
  [].forEach.call(document.querySelectorAll('.age'), function (b) { b.addEventListener('click', function () { audio(); SON.clic(); age = porte(b.dataset.age); sommaire(); }); });

  // ---------- le prénom ----------
  function propre(txt) {                 // ne garde que ce qu'on sait écrire
    txt = (txt || '').trim().replace(/\s+/g, '-').slice(0, 14);
    var out = '', i, c;
    for (i = 0; i < txt.length; i++) { c = txt[i]; var up = c.toUpperCase(), lo = c.toLowerCase(); if (c === '-' ? out && out.slice(-1) !== '-' : (M.CAPS[up] || M.SANS_ACCENT[up]) && (M.CUR[lo])) out += c; }
    return out.replace(/-$/, '');
  }
  function prenomCap() { return etat.prenom.toUpperCase(); }
  function prenomCur() { return etat.prenom.split('-').map(function (p) { var a = p[0].toUpperCase(); return ((M.MAJ[a] || M.MAJ_ACC[a]) ? a : p[0].toLowerCase()) + p.slice(1).toLowerCase(); }).join('-'); }
  function fichesPrenom() {
    if (!etat.prenom) return [];
    return petit() ? [M.fiche('caps', prenomCap(), etat.prenom, 'Ton prénom : ' + etat.prenom + '.')] : [M.fiche('cur', prenomCur(), etat.prenom, 'Ton prénom : ' + etat.prenom + '.')];
  }
  var apresPrenom = null;
  function ecranPrenom(suite) {
    apresPrenom = suite || null; ecran('prenom'); consigne('Mon prénom', 'Pour un grand');
    $('prenomChamp').value = etat.prenom; majPrenom();
  }
  function majPrenom() {
    var p = propre($('prenomChamp').value), v = $('prenomVu'); $('prenomOk').disabled = !p;
    if (!p) { v.innerHTML = ''; return; }
    var sauve = etat.prenom; etat.prenom = p; var f = (age || '7') === '4' ? M.fiche('caps', prenomCap()) : M.fiche('cur', prenomCur()); etat.prenom = sauve;
    var h0 = Math.min(-330, f.haut - 24), s = seyesMini(-30, f.l + 30, h0, 230);
    f.traits.forEach(function (t) { s += t.pts.length < 2 ? '<circle class="mp" cx="' + t.pts[0].x + '" cy="' + t.pts[0].y + '" r="8"/>' : '<path class="m" stroke-width="12" d="M' + ligne(t.pts) + '"/>'; });
    v.setAttribute('viewBox', '-30 ' + h0 + ' ' + (f.l + 60) + ' ' + (230 - h0)); v.innerHTML = s;
  }
  $('prenomChamp').addEventListener('input', majPrenom);
  $('prenomForm').addEventListener('submit', function (e) {
    e.preventDefault(); var p = propre($('prenomChamp').value); if (!p) return;
    etat.prenom = p; garde(); audio(); SON.clic(); $('prenomChamp').blur();
    if (apresPrenom) ouvre(apresPrenom); else sommaire();
  });
  $('prenomNon').addEventListener('click', function () { SON.clic(); sommaire(); });
  $('changePrenom').addEventListener('click', function () { audio(); SON.clic(); ecranPrenom(null); });

  // ---------- le sommaire : les étapes ----------
  function fichesDe(e) { return e.prenom ? fichesPrenom() : e.fiches; }
  function sommaire() {
    document.body.dataset.age = petit() ? '4' : '7';
    ecran('sommaire'); consigne('Choisis ta page', joueur() ? '' : age + ' ans');      // (« … d’écriture » était coupé sur un téléphone)
    var s = '', suivante = -1;
    var debut = avanceDe(age), libres = M.ETAPES[age].map(function (e, i) { return i; }).filter(function (i) { return !etat.fait[age][M.ETAPES[age][i].id]; });
    if (libres.length) suivante = libres.filter(function (i) { return i >= debut; })[0]; if (suivante === undefined) suivante = libres[0];      // les pages d'avant restent là, pour qui veut
    M.ETAPES[age].forEach(function (e, i) {
      var fs = fichesDe(e), f = e.vue ? M.fiche('cur', e.vue) : fs[0] || M.fiche(petit() ? 'caps' : 'cur', petit() ? 'MOI' : 'moi'), fait = etat.fait[age][e.id], enCours = etat.cours[age][e.id] || 0;
      s += '<button type="button" class="etape' + (fait ? ' faite' : '') + (i === suivante ? ' atoi' : '') + '" data-i="' + i + '" style="animation-delay:' + (i * 0.03) + 's"><i class="num">' + (i + 1) + '</i>' + mini(f) +
        '<b>' + e.titre + '</b><span>' + (e.prenom && etat.prenom ? etat.prenom : e.sous) + '</span>' +
        (fait ? '<svg class="coche" viewBox="0 0 24 24" role="img" aria-label="Page terminée"><circle cx="12" cy="12" r="11"/><path d="M6.500 12.500l3.500 3.500 7.500-8" fill="none"/></svg>' : enCours ? '<em>à continuer</em>' : i === suivante ? '<em>à toi !</em>' : '') + '</button>';
    });
    $('etapes').innerHTML = s;
    var n = Object.keys(etat.carnet[age]).length; $('nbCarnet').textContent = n ? '(' + n + ')' : '';
    if (parle()) dis('Choisis ta page.');
    var au = autreSerie(); $('autreSerie').hidden = !au; if (au) { $('autreSerie').textContent = au[1]; $('autreSerie').dataset.vers = au[0]; }
    if (joueur() && suivante > 3) { var bt = $('etapes').querySelector('.atoi'), rb = bt && bt.getBoundingClientRect(); if (bt && rb.bottom > innerHeight) window.scrollTo(0, Math.max(0, rb.top + window.scrollY - innerHeight * 0.4)); }      // la page « à toi » se voit tout de suite
    $('changePrenom').textContent = etat.prenom ? 'Changer le prénom' : 'Mon prénom';
  }
  $('etapes').addEventListener('click', function (e) {
    var b = e.target.closest('.etape'); if (!b) return;
    audio(); SON.clic(); var et = M.ETAPES[age][+b.dataset.i];
    if (et.prenom && !etat.prenom) ecranPrenom(et); else ouvre(et);
  });
  $('autreSerie').addEventListener('click', function () { audio(); SON.clic(); age = this.dataset.vers; sommaire(); });
  $('versCarnet').addEventListener('click', function () { audio(); SON.clic(); carnet(); });

  // ---------- une étape ----------
  function ouvre(e) {
    etape = e; liste = fichesDe(e); ecrits = [];
    rang = etat.cours[age][e.id] || 0; if (rang >= liste.length) rang = 0; iPhase = 0;
    if (!rang) etat.ecrit[age][e.id] = 0;
    titreDit = false; ecran('ecrire'); lance();
  }
  var titreDit = true;
  function perles() {
    var s = ''; liste.forEach(function (f, i) { s += '<i class="' + (i < rang ? 'ok' : i === rang ? 'ici' : '') + '"></i>'; });
    $('perles').innerHTML = liste.length > 1 ? s : '';
  }
  function phases() {
    var s = ''; etape.phases.forEach(function (p, i) { s += '<li class="' + (i < iPhase ? 'ok' : i === iPhase ? 'ici' : '') + '"><i></i>' + NOM_PHASE[p] + '</li>'; });
    $('phases').innerHTML = s;
  }

  // ---------- la page : mesures et lignes ----------
  var G = {}, T = null;
  var page = $('page'), toile = $('encre'), c2 = toile.getContext('2d', { desynchronized: true }) || toile.getContext('2d'), fond = $('fond'), dessus = $('dessus'), halos = $('halos');
  function estCur() { return F.genre === 'cur'; }
  function mesure() {
    var r = page.getBoundingClientRect(), d = Math.min(2.5, window.devicePixelRatio || 1), phase = T.phase, cur = estCur();
    G.W = r.width; G.H = r.height; G.m = G.W < 560 ? 26 : G.W < 900 ? 46 : 70; G.q = etiquette(); G.c = age === '9' && parLettre() ? 54 : 0;
    // la réglure grandit selon ce qu'on écrit : la hauteur utile est celle de la lettre elle-même (un e : un interligne ; un f : cinq)
    var haut = cur ? Math.min(-100, F.haut) - 48 : F.genre === 'geste' ? -345 : Math.min(-300, F.haut) - 55, bas = cur ? Math.max(0, F.bas) + 48 : Math.max(0, F.bas) + 55, rH = bas - haut;
    var marge = 44, dispo = G.W - G.m - 16, l = Math.max(F.l, 60), kmax = cur ? (/ /.test(F.txt) ? 0.7 : F.txt.length > 2 ? 1.3 : 1.5) : 1.5;
    var H = G.H - G.q - G.c;             // l'étiquette de la question, en haut, et les cases des lettres, en bas, gardent leur place
    G.deux = phase === 'cote'; G.empile = false; G.sep = 0;
    if (F.etroit) { marge = 10; kmax = 2; }
    var kSeul = Math.min((dispo - 2 * marge) / l, H / rH, kmax);
    if (!G.deux) { G.k = kSeul; }
    else {
      var kCote = Math.min((dispo - 3 * marge) / (2 * l), H / rH, kmax);
      var sep = Math.max(400, Math.ceil((F.bas - Math.min(F.haut, cur ? -100 : -300) + 50) / 400) * 400),   // la ligne du dessous : 4 interlignes plus bas, 8 si le modèle a boucles et jambages
          kPile = Math.min((dispo - 2 * marge) / l, H / (rH + sep), kmax);
      if (kCote >= (cur && F.txt.length > 2 ? 0.97 : 0.8) * kPile) { G.k = kCote; } else { G.k = kPile; G.empile = true; G.sep = sep; }
    }
    var k = G.k, lpx = l * k, base;
    if (G.deux && !G.empile) {
      var vide = (dispo - 2 * lpx) / 3, xa = G.m + vide, xb = G.m + 2 * vide + lpx; base = (H - rH * k) / 2 - haut * k + G.q;
      G.zm = { x: etat.main === 'g' ? xb : xa, y: base }; G.ze = { x: etat.main === 'g' ? xa : xb, y: base };
    } else if (G.deux) {
      base = (H - (rH + G.sep) * k) / 2 - haut * k + G.q;
      G.zm = { x: G.m + (dispo - lpx) / 2, y: base }; G.ze = { x: G.zm.x, y: base + G.sep * k };
    } else {
      base = (H - rH * k) / 2 - haut * k + G.q;
      G.ze = { x: G.m + (dispo - lpx) / 2, y: base }; G.zm = null;
      if (F.etroit) G.ze.x = G.m + 10 * k;
    }
    G.trait = petit() ? Math.max(6, Math.min(13, k * 15)) : Math.max(3, Math.min(6.5, k * 9));
    var lw = Math.round(G.W * d), lh = Math.round(G.H * d);
    if (toile.width !== lw || toile.height !== lh) { toile.width = lw; toile.height = lh; }      // changer la taille d'un canvas le recrée : seulement si la page a changé
    c2.setTransform(d, 0, 0, d, 0, 0);
    fond.setAttribute('viewBox', '0 0 ' + G.W + ' ' + G.H); dessus.setAttribute('viewBox', '0 0 ' + G.W + ' ' + G.H);
  }
  // tolérance, en unités du modèle (100 = un interligne) : large à 4 ans, jamais plus fine qu'un bout de doigt
  function tol() {
    var base = age === '3' ? 56 : age === '4' ? (F.genre === 'geste' ? 42 : 36) : (F.txt.length > 2 ? 21 : 19), minPx = age === '3' ? 30 : age === '4' ? 22 : 15;
    base = Math.max(base, minPx / G.k);
    if (T.phase !== 'pointille') base *= 1.15;
    return base * (1 + 0.15 * Math.min(3, T.essais));
  }
  function zone(z) { return 'translate(' + z.x.toFixed(2) + ' ' + z.y.toFixed(2) + ') scale(' + G.k.toFixed(4) + ')'; }
  function chemin(pts) { return pts.length < 2 ? '' : 'M' + ligne(pts); }
  function angle(t, i) { var a = t[Math.max(0, i - 2)], b = t[Math.min(t.length - 1, i + 2)]; return Math.atan2(b.y - a.y, b.x - a.x) * 180 / Math.PI; }
  function fleches(pts, cls) {
    var s = '', pas = Math.max(14, Math.round((F.genre === 'geste' ? 120 : 70) / (PAS * G.k))), i;
    for (i = Math.min(pts.length - 3, Math.round(pas * 0.45)); i < pts.length - 4; i += pas) s += '<path class="fl ' + (cls || '') + '" d="M-7 -6L3 0L-7 6" vector-effect="non-scaling-stroke" transform="translate(' + pts[i].x.toFixed(1) + ' ' + pts[i].y.toFixed(1) + ') rotate(' + angle(pts, i).toFixed(0) + ') scale(' + (1 / G.k).toFixed(3) + ')"/>';
    return s;
  }

  function dessine() {                   // tout ce qui ne bouge pas : les lignes Seyès, le décor, le modèle
    var s = '', k = G.k, base = G.ze.y, pas = 100 * k, n, y, x;
    if (petit() && F.genre !== 'geste') {            // à 4 ans, le « chemin » entre la ligne du bas et celle du haut
      [G.ze, G.zm].forEach(function (z) { if (z) s += '<rect class="chemin" x="' + G.m + '" width="' + (G.W - G.m) + '" y="' + (z.y - 300 * k) + '" height="' + (300 * k) + '"/>'; });
    }
    for (n = Math.ceil(-base / pas); (y = base + n * pas) < G.H; n++) s += '<line class="' + (((n % 4) + 4) % 4 === 0 ? 'sb' : 'sf') + '" x1="0" x2="' + G.W + '" y1="' + y.toFixed(1) + '" y2="' + y.toFixed(1) + '"/>';
    for (x = G.m + 4 * pas; x < G.W; x += 4 * pas) s += '<line class="sv" x1="' + x.toFixed(1) + '" x2="' + x.toFixed(1) + '" y1="0" y2="' + G.H + '"/>';
    s += '<line class="lm" x1="' + G.m + '" x2="' + G.m + '" y1="0" y2="' + G.H + '"/>';
    if (F.decor) s += '<g class="decor" transform="' + zone(G.ze) + '">' + F.decor + '</g>';
    if (G.zm) {                          // le modèle à copier, en entier, avec ses points de départ
      s += '<g class="mod" transform="' + zone(G.zm) + '">';
      F.traits.forEach(function (t, i) {
        s += t.pts.length < 2 ? '<circle class="mpt" cx="' + t.pts[0].x + '" cy="' + t.pts[0].y + '" r="' + (G.trait * 0.62 / k) + '"/>' : '<path class="mtr" stroke-width="' + (G.trait / k) + '" d="' + chemin(t.pts) + '"/>';
        if (t.pts.length > 1 && F.traits.length < 9) s += '<circle class="mdep" cx="' + t.pts[0].x + '" cy="' + t.pts[0].y + '" r="' + (5 / k) + '"/>';
      });
      s += '</g>';
    }
    s += '<g id="guide" transform="' + zone(G.ze) + '"></g>';
    fond.innerHTML = s;
    dessus.innerHTML = '<g id="zdemo"><path id="demoFond"/><path id="demo" pathLength="1"/></g><g id="depart"></g>' +
      '<g id="plume"><path d="M0 0l7 -20l10 5z" fill="#39405c"/><path d="M7 -20l26 -52l10 5l-26 52z" fill="' + T.couleur + '"/><path d="M33 -72l5 -9a5.500 5.500 0 0 1 10 5l-5 9z" fill="#f29a9a"/></g>';
    guides(); encre();
  }
  // ce qui dépend du trait en cours : pointillés, flèches, numéros, point de départ
  function guides() {
    var g = $('guide'); if (!g) return;
    var s = '', k = G.k, ep = G.trait / k, i, t, att = T.att, dx = T.dec.x, dy = T.dec.y;
    if (T.phase === 'pointille' && !T.fini) {
      for (i = T.libre ? 0 : T.ti; i < F.traits.length; i++) {
        t = i === T.ti && !T.libre ? att : F.traits[i].pts;
        if (T.libre && T.faits[i]) continue;
        s += t.length < 2 ? '<circle class="ppt' + (i === T.ti ? ' ici' : '') + '" cx="' + t[0].x + '" cy="' + t[0].y + '" r="' + (ep * 0.75) + '"/>' : '<path class="ptr' + (i === T.ti || T.libre ? ' ici' : '') + '" stroke-width="' + (ep * 0.8) + '" stroke-dasharray="' + (0.1) + ' ' + (ep * 2.1) + '" d="' + chemin(t) + '"/>';
      }
      if (T.libre) { for (i = 0; i < F.traits.length; i++) if (!T.faits[i]) s += fleches(F.traits[i].pts.slice(0, Math.round(F.traits[i].pts.length * 0.5))); }
      else if (att.length > 1) s += fleches(att);
      var plusieurs = F.traits.length > 1 && F.traits.length < 9 && !T.libre;
      if (plusieurs) for (i = F.traits.length - 1; i > T.ti; i--) { t = F.traits[i].pts[0]; s += '<g class="num" transform="translate(' + t.x + ' ' + t.y + ') scale(' + (1 / k) + ')"><circle r="11"/><text y="5">' + (i + 1) + '</text></g>'; }
    } else if (parLettre() && T.indice && !T.fini && att.length > 1) {
      var l = lettreIci(), fin = l ? Math.max(2, l.b - T.pos) : att.length - 1;
      s += '<path class="ptr ici" stroke-width="' + (ep * 0.8) + '" stroke-dasharray="0.1 ' + (ep * 2.1) + '" d="' + chemin(att.slice(0, fin + 1).map(function (p) { return { x: p.x + dx, y: p.y + dy }; })) + '"/>';
    }
    g.innerHTML = s;
    // les points de départ (un seul, ou un par trait dans les gestes libres) ; leur halo qui bat est en HTML, animé par le
    // compositeur : dans le SVG, il faisait recalculer et repeindre la page à chaque image, même quand personne n'écrit
    var d = $('depart'), pts = [], sd = '', sh = '';
    if (!T.fini) {
      if (T.libre) { for (i = 0; i < F.traits.length; i++) if (!T.faits[i]) pts.push(px(F.traits[i].pts[0])); }
      else pts.push(px({ x: att[0].x + dx, y: att[0].y + dy }));
    }
    pts.forEach(function (q) { sd += '<circle class="pt" r="8" cx="' + q.x.toFixed(1) + '" cy="' + q.y.toFixed(1) + '"/>'; sh += '<i style="left:' + q.x.toFixed(1) + 'px;top:' + q.y.toFixed(1) + 'px"></i>'; });
    d.innerHTML = sd; if (halos.dataset.vu !== sh) { halos.dataset.vu = sh; halos.innerHTML = sh; }
  }
  function px(p) { return { x: G.ze.x + p.x * G.k, y: G.ze.y + p.y * G.k }; }

  // ---------- l'encre ----------
  // T.encres : les traits gardés, en unités du modèle : [{ p: [x, y, e, x, y, e...], c }] (e : épaisseur relative)
  function traceEncre(c2, p, couleur) {
    var n = p.length / 3, i, k = G.k, ox = G.ze.x, oy = G.ze.y;
    c2.strokeStyle = c2.fillStyle = couleur; c2.lineCap = c2.lineJoin = 'round';
    if (n < 2) { c2.beginPath(); c2.arc(ox + p[0] * k, oy + p[1] * k, G.trait * 0.62, 0, 6.3); c2.fill(); return; }
    var mx = ox + p[0] * k, my = oy + p[1] * k;
    for (i = 1; i < n; i++) {
      var ax = ox + p[(i - 1) * 3] * k, ay = oy + p[(i - 1) * 3 + 1] * k, bx = ox + p[i * 3] * k, by = oy + p[i * 3 + 1] * k, nx = (ax + bx) / 2, ny = (ay + by) / 2;
      c2.lineWidth = G.trait * p[i * 3 + 2]; c2.beginPath(); c2.moveTo(mx, my); c2.quadraticCurveTo(ax, ay, nx, ny); c2.stroke(); mx = nx; my = ny;
      if (i === n - 1) { c2.beginPath(); c2.moveTo(mx, my); c2.lineTo(bx, by); c2.stroke(); }
    }
  }
  function encre() {                     // on ne redessine tout que lorsque la page change (taille, effacement, encre qui pâlit)
    c2.clearRect(0, 0, G.W, G.H);
    T.encres.forEach(function (e) { traceEncre(c2, e.p, e.c); });
    T.fondus.forEach(function (e) { c2.globalAlpha = e.a; traceEncre(c2, e.p, '#9aa0b8'); });
    c2.globalAlpha = 1;
    if (course) traceEncre(c2, course.p, T.couleur);
  }
  // l'encre refusée pâlit en un tiers de seconde, sur le même canvas (un second canvas par-dessus coûtait bien plus cher à composer)
  var fondEnCours = false;
  function palit() {
    T.fondus.forEach(function (e) { e.a -= CALME ? 1 : 0.05; }); T.fondus = T.fondus.filter(function (e) { return e.a > 0; });
    encre(); if (T.fondus.length) requestAnimationFrame(palit); else fondEnCours = false;
  }
  function faitPalir(p) { T.fondus.push({ p: p, a: 0.85 }); if (!fondEnCours) { fondEnCours = true; requestAnimationFrame(palit); } }

  // ---------- la démonstration : le crayon écrit le geste ----------
  var jeton = 0;
  function stopDemo() { jeton++; var d = $('demo'), p = $('plume'), f = $('demoFond'); if (d) d.setAttribute('d', ''); if (f) f.setAttribute('d', ''); if (p) p.style.display = 'none'; }
  // traitsD : [points] dans le repère de la zone z ; la plume les écrit l'un après l'autre
  function demo(traitsD, z, apres) {
    stopDemo(); var moi = jeton, d = $('demo'), plume = $('plume'), fondD = $('demoFond'), zd = $('zdemo'), ti = 0, i = 0, dernier = 0, attente = 250;
    var vit = (petit() ? 300 : F.txt.length > 2 ? 430 : 330) / PAS / 1000;
    if (!d || !traitsD.length) return;
    zd.setAttribute('transform', zone(z)); d.setAttribute('stroke', T.couleur); d.setAttribute('stroke-width', G.trait / G.k); fondD.setAttribute('stroke-width', G.trait / G.k);
    fondD.setAttribute('d', '');
    function pose(t, j) { var q = t[Math.min(t.length - 1, Math.round(j))]; plume.style.display = ''; plume.setAttribute('transform', 'translate(' + (z.x + q.x * G.k).toFixed(1) + ' ' + (z.y + q.y * G.k).toFixed(1) + ')'); }
    function debut() { var t = traitsD[ti]; d.setAttribute('d', t.length > 1 ? chemin(t) : 'M' + t[0].x + ' ' + t[0].y + 'l0.1 0'); d.style.strokeDasharray = t.length > 1 ? '1 1' : 'none'; d.style.strokeDashoffset = t.length > 1 ? 1 : 0; pose(t, 0); }
    function fin() { d.setAttribute('d', ''); fondD.setAttribute('d', ''); plume.style.display = 'none'; if (apres) apres(); }
    if (CALME) {                         // sans mouvement : le geste entier apparaît un instant, avec ses flèches
      fondD.setAttribute('d', traitsD.map(function (t) { return t.length > 1 ? chemin(t) : 'M' + t[0].x + ' ' + t[0].y + 'l0.1 0'; }).join(''));
      fondD.setAttribute('stroke', T.couleur); setTimeout(function () { if (moi === jeton) fin(); }, 2200); return;
    }
    fondD.setAttribute('stroke', T.couleur);
    function pas(h) {
      if (moi !== jeton) return;
      var dt = Math.min(60, h - (dernier || h)); dernier = h; var t = traitsD[ti];
      if (attente > 0) {
        attente -= dt;
        if (attente <= 0 && i > 0) { fondD.setAttribute('d', fondD.getAttribute('d') + (t.length > 1 ? chemin(t) : 'M' + t[0].x + ' ' + t[0].y + 'l0.1 0')); ti++; i = 0; if (ti >= traitsD.length) { attente = 0; setTimeout(function () { if (moi === jeton) fin(); }, 500); return; } debut(); attente = 260; }
        requestAnimationFrame(pas); return;
      }
      i += dt * vit; if (i >= t.length - 1) { i = Math.max(t.length - 1, 0.001); attente = 200; }
      pose(t, i); if (t.length > 1) d.style.strokeDashoffset = 1 - i / (t.length - 1);
      requestAnimationFrame(pas);
    }
    debut(); requestAnimationFrame(pas);
  }
  function demoTout() {                  // montre le geste là où il se lit le mieux : sur le modèle s'il y en a un, sinon sur la ligne
    var z = G.zm || G.ze, tr;
    if (G.zm) tr = F.traits.map(function (t) { return t.pts; });
    else if (T.libre) { tr = []; F.traits.forEach(function (t, i) { if (!T.faits[i] && tr.length < 2) tr.push(t.pts); }); }
    else { tr = [T.att.map(function (p) { return { x: p.x + T.dec.x, y: p.y + T.dec.y }; })]; if (!parLettre()) F.traits.slice(T.ti + 1).forEach(function (t) { tr.push(t.pts.map(function (p) { return { x: p.x + T.dec.x, y: p.y + T.dec.y }; })); }); }
    if (parLettre()) { var l = lettreIci(); if (l && tr[0].length > 1) tr[0] = tr[0].slice(0, Math.max(2, l.b - T.pos) + 1); }
    demo(tr, z);
  }
  function demoTrait() {                 // après une erreur : seulement le trait attendu
    var z = G.zm || G.ze, t = G.zm ? F.traits[T.ti].pts : T.att.map(function (p) { return { x: p.x + T.dec.x, y: p.y + T.dec.y }; });
    if (parLettre()) return;
    demo([t], z);
  }

  // ---------- une fiche, une phase ----------
  function nomFiche(f) {
    if (f.genre === 'geste') return f.nom;
    if (f.genre === 'chiffre') return 'Le chiffre ' + f.nom;
    if (f.genre === 'cap') return 'La lettre ' + f.nom;
    if (f.genre === 'caps') return 'Mon prénom';
    if (etape.prenom) return 'Mon prénom';
    if (etape.id === 'dictee') return 'La dictée';
    if (parLettre()) return etape.titre;
    if (f.txt.length === 1) return (/[A-ZÉÈÀÇ]/.test(f.txt) ? 'La majuscule ' : 'La lettre ') + f.txt;
    if (/ /.test(f.txt)) return 'La phrase';
    if (/^liaisons/.test(etape.id)) return 'Les lettres ' + f.txt;      // « vr » ou « bl » ne sont pas des syllabes
    return etape.id === 'syllabes' ? 'La syllabe ' + f.txt : 'Le mot ' + f.txt;
  }
  function consignePhase() {
    var p = T.phase, g = F.genre;
    if (g === 'geste') return F.dit;
    if (p === 'question') return 'Trouve le mot, puis écris-le en attaché.';
    if (p === 'copie') return T.montre ? 'Lis bien. Quand tu as retenu, cache et écris.' : 'Écris de mémoire, en attaché.';
    if (p === 'pointille') return petit() ? 'Repasse sur les pointillés. Pars du point vert.' : 'Repasse sur les pointillés, en partant du point vert.';
    if (p === 'cote') return G.empile ? 'Copie le modèle sur la ligne du dessous.' : 'Écris à côté du modèle. Pars du point vert.';
    if (p === 'memoire') return petit() ? 'Maintenant sans modèle. Tu t’en souviens ?' : 'De mémoire maintenant : le modèle est caché.';
    return / /.test(F.txt) ? 'Écoute la phrase, puis écris-la sans rien oublier.' : 'Écoute le mot, puis écris-le lettre après lettre.';
  }
  function parole() {
    if (F.genre === 'geste') return F.dit;
    if (F.q) return F.q.dit;
    if (T.phase === 'copie') return T.montre ? F.txt + ' … Lis bien, cache la phrase, puis écris-la de mémoire.' : 'Écris la phrase de mémoire.';
    if (T.phase === 'dictee' && / /.test(F.txt)) return 'Écris la phrase : ' + F.txt + ' … À la fin, ' + ({ '?': 'un point d’interrogation', '!': 'un point d’exclamation', '.': 'un point' }[F.txt.slice(-1)]) + (/,/.test(F.txt) ? ', et une virgule au milieu' : '') + '.';
    if (T.phase === 'dictee') return 'Écris le mot : ' + F.txt + '.';
    var nom = F.dit || (nomFiche(F) + '.');
    if (F.genre === 'cur' && F.txt.length > 1 && !F.dit && !etape.prenom) nom = F.txt + (/ /.test(F.txt) ? '' : '.');
    return (iPhase === 0 ? nom + ' ' : '') + consignePhase();
  }
  // Sur une page étroite (téléphone, tablette debout), un geste de 4 ans ne garde que sa moitié gauche, en plus grand.
  function etroit(f) {
    var g = {}, k, garde = [], l = 0;
    for (k in f) g[k] = f[k];
    f.traits.forEach(function (t) { var b = M.boite([t.pts]); if (b.x1 <= 640) { garde.push(t); l = Math.max(l, b.x1); } });
    if (!garde.length) {                 // un long trait : on le coupe là où il repasse à sa hauteur de départ (au pied d'un pont, d'une vague)
      f.traits.forEach(function (t) {
        var b = M.boite([t.pts]), y0 = t.pts[0].y, i, coupe = -1;
        if (b.x1 - b.x0 < 420) { garde.push({ pts: t.pts.map(function (p) { return { x: p.x - Math.max(0, b.x0 - 150), y: p.y }; }), g: t.g }); l = Math.max(l, b.x1 - Math.max(0, b.x0 - 150)); g.decor = '<g transform="translate(' + (-Math.max(0, b.x0 - 150)) + ' 0)">' + f.decor + '</g>'; return; }
        for (i = 20; i < t.pts.length; i++) if (t.pts[i].x <= 585 && Math.abs(t.pts[i].y - y0) < 5) coupe = i;
        if (coupe < 0) for (i = 0; i < t.pts.length; i++) if (t.pts[i].x <= 540) coupe = i;
        garde.push({ pts: t.pts.slice(0, coupe + 1), g: t.g }); l = Math.max(l, t.pts[coupe].x);
      });
    }
    g.traits = garde; g.l = Math.max(480, l + 40); g.etroit = true; g.libre = f.libre && garde.length > 1;
    return g;
  }
  // ---------- écrire sans modèle : une question, une dictée, une phrase cachée ----------
  function parLettre() { return !!T && (T.phase === 'dictee' || T.phase === 'question' || T.phase === 'copie'); }      // on avance lettre par lettre, les cases se remplissent
  function etiquette() {                 // le texte de la question en haut de la page ; rend la place qu'il prend
    var b = $('question'), t = T.phase === 'copie' ? (T.montre ? F.txt : 'À toi, de mémoire !') : F.q ? (T.fini ? F.q.oui : F.q.texte) : '';
    b.hidden = !t; document.body.classList.toggle('avecQuestion', !!t); if (!t) { $('questionTxt').textContent = ''; return 0; }
    b.classList.toggle('trouve', T.fini && !!F.q); b.classList.toggle('phrase', !!T.montre); b.style.minHeight = '';
    if (T.phase !== 'copie' && !T.fini) { $('questionTxt').textContent = nb(F.q.oui); T.hq = b.offsetHeight; }      // la règle, plus longue, prendra la même place : la page ne bouge pas quand elle arrive
    $('questionTxt').textContent = nb(t); $('cache').hidden = !T.montre; if (T.phase === 'copie' && T.montre) T.hq = b.offsetHeight;
    T.hq = Math.max(T.hq || 0, b.offsetHeight); b.style.minHeight = T.hq + 'px'; $('conseil').style.top = T.hq + 16 + 'px'; return T.hq + 10;
  }
  function nb(t) { return t.replace(/« /g, '«\u00a0').replace(/ ([»?!:;])/g, '\u00a0$1'); }      // jamais un guillemet ou un « ? » seul au début d'une ligne
  function cacheTout() { if (!T || !T.montre) return; T.montre = false; clearTimeout(minuterie); tais(); etiquette(); $('question').classList.add('cachee'); consigne(nomFiche(F), consignePhase()); conseil(''); if (parle()) dis(parole()); }
  $('cache').addEventListener('click', function () { audio(); SON.clic(); cacheTout(); });
  // ce qu'on dira au moteur commun : une fois par fiche jamais réussie, à la fin de sa dernière phase
  var bilan = { f: null };
  function rangPhase(p) { return etape.phases.indexOf(p) + (p === 'pointille' ? 0 : 1); }
  function neuve(f) { var o = etat.carnet[age][etape.id + '/' + f.id]; return !etat.fait[age][etape.id] && !(o && (o.r || 0) >= rangPhase(etape.phases[etape.phases.length - 1])); }
  function rendCompte() {      // un geste refusé n'est pas encore une erreur (une main tremble) ; un mauvais mot, un mauvais accent ou une lettre montrée, si
    if (!bilan.neuve || !joueur() || !JR.resultat) return; bilan.neuve = false; JR.resultat(bilan.fautes < 2 && !bilan.faux);
  }
  function lance() {                     // ouvre la fiche « rang » à la phase « iPhase »
    F = liste[rang];
    if (F.genre === 'geste') { var rp = page.getBoundingClientRect(); if (rp.width < 1.05 * rp.height) F = etroit(F); } clearTimeout(minuterie); stopDemo();
    var phase = etape.phases[iPhase];
    T = { phase: phase, ti: 0, att: null, pos: 0, dec: { x: 0, y: 0 }, essais: 0, fautes: 0, lignes: 0, somme: 0, poids: 0, encres: [], fondus: [], fini: false, indice: false, aides: 0, taps: 0, montre: phase === 'copie',
      libre: !!F.libre && F.traits.length > 1, faits: {}, raison: '', couleur: petit() ? FEUTRES[(rang + iPhase) % FEUTRES.length] : PLUME };
    T.att = F.traits[0].pts;
    if (bilan.f !== F) bilan = { f: F, fautes: 0, faux: false, neuve: neuve(F) };
    document.body.classList.remove('bravo'); page.dataset.phase = phase; $('question').classList.remove('cachee'); $('conseil').style.top = '';
    [].forEach.call($('etoiles').children, function (i) { i.className = ''; });
    conseil(''); $('eclair').hidden = true;
    mesure(); consigne(nomFiche(F), consignePhase()); dessine(); perles(); phases(); cases();
    if (parle() || parLettre()) dis((titreDit || !parle() || petit() && age !== '3' ? '' : etape.titre + ' ') + parole(), phase === 'dictee' ? eclair : null); titreDit = true;
    if (phase === 'pointille' || (phase === 'cote' && iPhase === 0)) minuterie = setTimeout(demoTout, petit() ? 900 : 450);
  }
  function eclair() {                    // sans voix (ou son coupé) : le mot se montre un instant, puis se cache
    if (!T || T.phase !== 'dictee' || T.fini || document.body.dataset.ecran !== 'ecrire') return;
    var e = $('eclair'); e.textContent = F.txt; e.hidden = false; e.style.animation = 'none'; void e.offsetWidth; e.style.animation = '';
    clearTimeout(eclair.t); eclair.t = setTimeout(function () { e.hidden = true; }, 2600);
  }
  function lettreIci() {                 // la lettre du mot où en est le crayon
    if (!F.lettres) return null; var i, l;
    for (i = 0; i < F.lettres.length; i++) { l = F.lettres[i]; if (l.ti === T.ti && T.pos < l.b - 1) return l; }
    return null;
  }
  function cases() {                     // dictée : une case par lettre, qui se remplit quand la lettre est écrite
    var c = $('cases'); document.body.classList.toggle('avecCases', parLettre()); if (!parLettre()) { c.innerHTML = ''; return; }
    var s = '', n = 0, dernier = 0, large = Math.max(13, Math.min(34, Math.floor((G.W - 24) / F.txt.length) - 4));
    F.txt.split('').forEach(function (ch) {      // une case par lettre ; un blanc entre les mots, une petite case pour chaque signe
      if (ch === ' ') { s += '<b></b>'; return; }
      var l = F.lettres[n], ok, ti;
      if (l && l.ch === ch) { n++; ok = T.fini || l.ti + (l.n || 1) - 1 < T.ti || (l.ti === T.ti && !(l.n > 1) && T.pos >= l.b - 2); dernier = l.ti; }
      else { ti = -1; F.traits.forEach(function (t, k) { if (ti < 0 && k > dernier && t.ch === ch) ti = k; }); dernier = Math.max(dernier, ti); ok = T.fini || ti >= 0 && T.ti > ti; }
      s += '<i class="' + (ok ? 'ok' : '') + (l && l.ch === ch || !/[’,.?!]/.test(ch) ? '' : ' signe') + '">' + (ok ? ch : '') + '</i>';
    });
    c.innerHTML = s; c.style.setProperty('--case', large + 'px');
  }
  function conseil(t, dire) {
    var c = $('conseil'); c.hidden = !t; if (!t) return;
    c.textContent = nb(t); c.style.animation = 'none'; void c.offsetWidth; c.style.animation = '';
    if (dire !== false && parle()) dis(t);
  }
  $('montre').addEventListener('click', function () {
    if (!T || T.fini) return; audio(); SON.clic(); conseil('');
    if (T.phase === 'copie') {           // revoir la phrase : une fois sans que cela compte, ensuite c'est une aide
      if (T.montre) return; T.revu = (T.revu || 0) + 1; if (T.revu > 1) { bilan.faux = true; T.indice = true; guides(); }
      T.montre = true; $('question').classList.remove('cachee'); etiquette(); consigne(nomFiche(F), consignePhase()); if (parle()) dis(parole()); return;
    }
    if (parLettre()) { T.indice = true; bilan.faux = true; guides(); dis(parole(), T.phase === 'dictee' ? eclair : null); }
    demoTout();
  });
  $('reecouter').addEventListener('click', function () { audio(); dis('Choisis ta page.'); });
  $('ecoute').addEventListener('click', function () { if (!T) return; audio(); dis(parole(), T.phase === 'dictee' ? eclair : null); });
  $('efface').addEventListener('click', function () { if (!T) return; audio(); SON.clic(); lance(); });      // les erreurs déjà faites sur cette fiche restent comptées (bilan)
  $('passe').addEventListener('click', function () { if (!T) return; audio(); SON.clic(); avance(true); });

  // ---------- regarder le geste ----------
  function dist(a, b) { return Math.hypot(a.x - b.x, a.y - b.y); }
  function longueur(pts) { var l = 0, i; for (i = 1; i < pts.length; i++) l += dist(pts[i - 1], pts[i]); return l; }
  function echant(pts, n) {              // n points à égale distance le long du trait
    var L = longueur(pts), out = [pts[0]], pas = L / (n - 1), reste = pas, i, a, b, d, u;
    if (L < 1e-6) { for (i = 1; i < n; i++) out.push(pts[0]); return out; }
    for (i = 1; i < pts.length && out.length < n; i++) {
      a = pts[i - 1]; b = pts[i]; d = dist(a, b); if (!d) continue; u = reste;
      while (u <= d + 1e-9 && out.length < n) { out.push({ x: a.x + (b.x - a.x) * u / d, y: a.y + (b.y - a.y) * u / d }); u += pas; }
      reste = u - d;
    }
    while (out.length < n) out.push(pts[pts.length - 1]);
    return out;
  }
  function milieu(pts) { var x = 0, y = 0; pts.forEach(function (p) { x += p.x; y += p.y; }); return { x: x / pts.length, y: y / pts.length }; }
  function borne(v, lim) { return Math.max(-lim, Math.min(lim, v)); }
  function rayon(pts, c) { var s = 0; pts.forEach(function (p) { s += (p.x - c.x) * (p.x - c.x) + (p.y - c.y) * (p.y - c.y); }); return Math.sqrt(s / pts.length); }
  // Apparie deux traits de n points en laissant un peu de jeu sur le rythme, et rend trois mesures :
  //   d : l'écart moyen ; p90 : l'écart que neuf points sur dix ne dépassent pas ;
  //   dir : l'accord des directions le long du chemin (1 : on avance partout comme le modèle ; 0 : rien à voir ; -1 : à l'envers).
  // L'écart moyen seul laissait passer un gribouillage resté près du trait, ou un trait droit à la place d'une courbe.
  function compare(A, B) {
    var n = A.length, r = Math.max(4, Math.round(n * 0.14)), INF = 1e12, D = new Float64Array(n * n), i, j, d, m;
    for (i = 0; i < n * n; i++) D[i] = INF;
    for (i = 0; i < n; i++) for (j = Math.max(0, i - r); j <= Math.min(n - 1, i + r); j++) {
      d = Math.hypot(A[i].x - B[j].x, A[i].y - B[j].y);
      if (!i && !j) { D[0] = 2 * d; continue; }
      m = INF;
      if (i && j && D[(i - 1) * n + j - 1] + 2 * d < m) m = D[(i - 1) * n + j - 1] + 2 * d;
      if (i && D[(i - 1) * n + j] + d < m) m = D[(i - 1) * n + j] + d;
      if (j && D[i * n + j - 1] + d < m) m = D[i * n + j - 1] + d;
      D[i * n + j] = m;
    }
    var w = Math.max(2, Math.min(4, Math.round(n / 12))), ec = [], sc = 0, sp = 0;
    i = j = n - 1;
    for (;;) {                           // on remonte l'appariement, de la fin au début
      ec.push(Math.hypot(A[i].x - B[j].x, A[i].y - B[j].y));
      var a0 = A[Math.max(0, i - w)], a1 = A[Math.min(n - 1, i + w)], b0 = B[Math.max(0, j - w)], b1 = B[Math.min(n - 1, j + w)];
      var ax = a1.x - a0.x, ay = a1.y - a0.y, bx = b1.x - b0.x, by = b1.y - b0.y, la = Math.hypot(ax, ay);
      if (la > 1e-6) sc += (ax * bx + ay * by) / la;
      sp += Math.hypot(bx, by);
      if (!i && !j) break;
      var c1 = i && j ? D[(i - 1) * n + j - 1] : INF, c2 = i ? D[(i - 1) * n + j] : INF, c3 = j ? D[i * n + j - 1] : INF;
      if (c1 <= c2 && c1 <= c3) { i--; j--; } else if (c2 <= c3) i--; else j--;
    }
    ec.sort(function (x, y) { return x - y; });
    return { d: D[n * n - 1] / (2 * n), p90: ec[Math.floor(0.9 * (ec.length - 1))], dir: sp > 1e-6 ? sc / sp : 1 };
  }
  function aire(P, a, b) {                // aire signée balayée entre les points a et b (son signe dit dans quel sens ça tourne)
    var s = 0, i; for (i = a; i < b; i++) s += P[i].x * P[i + 1].y - P[i + 1].x * P[i].y;
    return (s + P[b].x * P[a].y - P[a].x * P[b].y) / 2;
  }
  // Le rond tourné à l'envers : par morceaux, on compare le sens dans lequel tournent le modèle et l'enfant.
  function tourneMal(Uu, Eu, L) {
    var m = Math.max(1, Math.min(14, Math.round(L / 140))), n = Eu.length, pas = (n - 1) / m, k, ae = [], au = [], seuil = 0.055 * (L / m) * (L / m);
    for (k = 0; k < m; k++) { var a = Math.round(k * pas), b = Math.round((k + 1) * pas); ae.push(aire(Eu, a, b)); au.push(aire(Uu, a, b)); }
    for (k = 0; k < m; k++) {
      if (Math.abs(ae[k]) < seuil || ae[k] * au[k] >= 0 || Math.abs(au[k]) < 0.45 * Math.abs(ae[k])) continue;
      var voisin = (k > 0 && ae[k - 1] * au[k] > 0 && Math.abs(ae[k - 1]) > 0.5 * Math.abs(au[k])) || (k < m - 1 && ae[k + 1] * au[k] > 0 && Math.abs(ae[k + 1]) > 0.5 * Math.abs(au[k]));
      if (!voisin) return true;
    }
    return false;
  }
  function boiteDe(pts) { var b = { x0: 1e9, y0: 1e9, x1: -1e9, y1: -1e9 }; pts.forEach(function (p) { b.x0 = Math.min(b.x0, p.x); b.x1 = Math.max(b.x1, p.x); b.y0 = Math.min(b.y0, p.y); b.y1 = Math.max(b.y1, p.y); }); return b; }
  // Pose le trait U de l'enfant à côté du trait E : ramenés au même nombre de points, U est recentré sur E (de « lim » au plus)
  // et, si « ech » le permet, remis à sa taille : [mini, maxi] garde les proportions (un geste un peu plus petit ou plus grand
  // reste le bon geste) ; 'libre' étire largeur et hauteur à part, sans limite de place (la bonne forme, mais mal posée ?).
  function forme(U, E, lim, ech) {
    var Lu = longueur(U), Le = longueur(E), N = Math.max(12, Math.min(150, Math.round(Math.max(Lu, Le) / 11)));
    var Eu = echant(E, N), Uu = echant(U, N), ce = milieu(Eu), cu = milieu(Uu), sx = 1, sy = 1;
    if (ech === 'libre') {
      var be = boiteDe(Eu), bu = boiteDe(Uu);
      if (be.x1 - be.x0 > 40 && bu.x1 - bu.x0 > 8) sx = Math.max(0.4, Math.min(2.5, (be.x1 - be.x0) / (bu.x1 - bu.x0)));
      if (be.y1 - be.y0 > 40 && bu.y1 - bu.y0 > 8) sy = Math.max(0.4, Math.min(2.5, (be.y1 - be.y0) / (bu.y1 - bu.y0)));
      ce = { x: (be.x0 + be.x1) / 2, y: (be.y0 + be.y1) / 2 }; cu = { x: (bu.x0 + bu.x1) / 2, y: (bu.y0 + bu.y1) / 2 };
    } else if (ech) { var re = rayon(Eu, ce), ru = rayon(Uu, cu); if (re > 20 && ru > 4) sx = sy = Math.max(ech[0], Math.min(ech[1], re / ru)); }
    var t = { x: borne(ce.x - cu.x, lim.x), y: borne(ce.y - cu.y, lim.y) };
    var Ut = Uu.map(function (p) { return { x: cu.x + (p.x - cu.x) * sx + t.x, y: cu.y + (p.y - cu.y) * sy + t.y }; }), c = compare(Ut, Eu);
    var bt = boiteDe(Ut), bm = boiteDe(Eu);
    c.deb = dist(Ut[0], Eu[0]); c.fin = dist(Ut[N - 1], Eu[N - 1]); c.t = t; c.s = sx; c.sy = sy;
    c.boite = Math.max(Math.abs(bt.x1 - bt.x0 - bm.x1 + bm.x0), Math.abs(bt.y1 - bt.y0 - bm.y1 + bm.y0));    // un « < » n'est pas un trait debout : il prend bien plus de place en largeur
    c.ratio = longueur(Uu) / Math.max(1, longueur(Eu)); c.tourne = tourneMal(Uu, Eu, Math.max(Lu, Le)); c.j = E.length - 1;
    return c;
  }
  // L'enfant a peut-être levé le crayon en route : on cherche le début de E qui va jusque-là où il s'est arrêté. Quand le
  // modèle repasse sur lui-même (les jambes du n, du m, du p), plusieurs endroits conviennent : on garde celui qui ressemble le plus.
  function debutDe(U, E, lim) {
    var Lu = longueur(U), n = E.length, uf = U[U.length - 1];
    var t0 = { x: borne(E[0].x - U[0].x, lim.x), y: borne(E[0].y - U[0].y, lim.y) };
    var jmin = Math.min(n - 1, Math.floor(0.55 * Lu / PAS)), jmax = Math.min(n - 1, Math.ceil(1.7 * Lu / PAS) + 3), j, ds = [], cands = [], dmin = 1e9;
    for (j = jmin; j <= jmax; j++) { ds[j] = Math.hypot(E[j].x - uf.x - t0.x, E[j].y - uf.y - t0.y); dmin = Math.min(dmin, ds[j]); }
    for (j = jmin; j <= jmax; j++) if ((j === jmin || ds[j] <= ds[j - 1]) && (j === jmax || ds[j] < ds[j + 1]) && ds[j] <= dmin + 30) cands.push(j);
    cands.sort(function (a, b) { return ds[a] - ds[b]; });
    var finE = Math.max(2, Math.round(Math.min(40, 0.1 * n * PAS) / PAS)), mieux = null, vus = {};
    cands.slice(0, 4).forEach(function (best) {
      if (best >= n - 1 - finE) best = n - 1;
      if (vus[best]) return; vus[best] = 1;
      var c = forme(U, E.slice(0, best + 1), lim, null); c.j = best; c.ratio = Lu / Math.max(1, best * PAS); c.cout = c.d * (1 + Math.abs(1 - c.ratio)) / Math.max(0.2, c.dir);
      if (!mieux || c.cout < mieux.cout) mieux = c;
    });
    return mieux;
  }
  // les seuils du regard, selon l'âge : plus larges à 4 ans. p90, deb, fin : en multiples de la tolérance.
  // Réglés sur des milliers de tracés simulés (outils/traces.js) : une main qui tremble fort donne au pire d = 0,3 tolérance,
  // p90 = 0,6, deb = fin = 0,65, boite = 0,9 et dir = 0,84 ; un gribouillage, un trait droit pour une courbe ou un autre trait
  // dépassent presque toujours l'un de ces seuils. Chaque refus relâche un peu la tolérance : personne ne reste coincé.
  function seuils() { return age === '3' ? SEUILS3 : age === '4' ? SEUILS4 : SEUILS7; }
  var SEUILS3 = { dir: 0.52, p90: 1.9, deb: 1.9, fin: 2, boite: 2.4, ech: [0.65, 1.5], long: [0.55, 2.4] };
  var SEUILS4 = { dir: 0.62, p90: 1.8, deb: 1.6, fin: 1.8, boite: 2.2, ech: [0.7, 1.4], long: [0.6, 2] }, SEUILS7 = { dir: 0.68, p90: 1.8, deb: 1.5, fin: 1.7, boite: 2.2, ech: [0.78, 1.28], long: [0.6, 1.7] };
  function bonne(c, tl, S, fin) { return c.d <= tl && c.dir >= S.dir && c.p90 <= S.p90 * tl && c.deb <= S.deb * tl && c.boite <= S.boite * tl && (!fin || c.fin <= S.fin * tl); }
  function limites() {                   // de combien le geste peut être décalé par rapport à l'endroit prévu
    if (T.phase === 'pointille') { var t = tol() * 0.55; return { x: t, y: t }; }
    var premier = T.ti === 0 && T.pos === 0;
    if (petit()) return premier ? { x: 150, y: 70 } : { x: 55, y: 45 };
    return premier ? { x: F.txt.length > 2 ? 120 : 90, y: 36 } : { x: 48, y: 30 };
  }
  function attenduDe(i) { var d = T.dec; return (i === T.ti ? T.att : F.traits[i].pts).map(function (p) { return { x: p.x + d.x, y: p.y + d.y }; }); }
  function hautBas(pts) { var a = 1e9, b = -1e9; pts.forEach(function (p) { a = Math.min(a, p.y); b = Math.max(b, p.y); }); return { haut: a, bas: b }; }
  // les hauteurs sur les lignes du cahier (7 ans) : rend un conseil, ou '' si tout va bien
  function lignes(U, E) {
    if (!estCur() || longueur(E) < 60) return '';
    var u = hautBas(U), e = hautBas(E), seuil = Math.max(36, 0.1 * (e.bas - e.haut), 17 / G.k), dh = u.haut - e.haut, db = u.bas - e.bas;   // un f, haut de cinq interlignes, a droit à un peu plus de jeu qu'un e
    var cible = Math.round(-e.haut / 100), sous = Math.round(e.bas / 100);
    if (dh > seuil) return cible >= 3 ? 'Ta boucle doit monter jusqu’à la troisième ligne.' : cible === 2 ? 'Monte jusqu’à la deuxième ligne.' : 'Ta lettre doit toucher la première petite ligne.';
    if (dh < -seuil) return cible >= 3 ? 'Pas plus haut que la troisième ligne.' : cible === 2 ? 'Arrête-toi à la deuxième ligne.' : 'Pas si haut : arrête-toi à la première petite ligne.';
    if (db < -seuil) return sous >= 2 ? 'Descends de deux lignes sous la ligne d’écriture.' : 'Pose bien ta lettre sur la grosse ligne.';
    if (db > seuil) return sous >= 2 ? 'Pas plus bas que deux lignes sous la ligne d’écriture.' : 'Reste posé sur la grosse ligne, sans passer dessous.';
    return '';
  }
  function ou(E) {                       // où commence le trait, dit simplement
    var hb = hautBas(F.traits.reduce(function (a, t) { return a.concat(t.pts); }, [])), y = E[0].y - T.dec.y, h = hb.bas - hb.haut;
    if (h < 40) return 'Pars du point vert.';
    if (y < hb.haut + 0.3 * h) return 'Commence en haut, sur le point vert.';
    if (y > hb.bas - 0.3 * h) return estCur() ? 'Commence sur la ligne, au point vert.' : 'Commence en bas, sur le point vert.';
    return 'Pars du point vert.';
  }

  // Le mot écrit n'est-il pas l'un des pièges de la question ? On mesure le trait de l'enfant contre chaque mauvaise réponse, au même endroit du mot :
  // il faut qu'il lui ressemble nettement plus qu'à la bonne. r : la mesure contre la bonne réponse, si elle a été acceptée.
  function piege(U, r, tl, lim, S) {
    if (!F.q || !parLettre()) return ''; var trouve = '', dm = r ? Math.min(0.85 * r.d, r.d - 1.5) : tl, ici = T.att[0];
    Object.keys(F.q.pieges).forEach(function (mot) {
      var tr = M.mot(mot).traits, t = tr[T.ti], E, c; if (!t || t.pts.length < 2 || t.g !== 'fil') return;
      if (T.pos && !(t.pts[T.pos] && dist(t.pts[T.pos], ici) < 6)) return;
      E = t.pts.slice(T.pos).map(function (p) { return { x: p.x + T.dec.x, y: p.y + T.dec.y }; }); if (E.length < 12) return;
      c = forme(U, E, lim, S.ech); if (bonne(c, tl, S, true) && c.ratio > 0.8 && c.ratio < 1.35 && c.d < dm) { dm = c.d; trouve = mot; }
    });
    return trouve;
  }
  // L'accent posé est-il le bon ? aigu : il descend vers la gauche ; grave : vers la droite ; circonflexe : une pointe en haut
  function quelAccent(P) {
    var a = P[0], b = P[P.length - 1], h = hautBas(P).haut, l = Math.abs(b.x - a.x), v = Math.abs(b.y - a.y);
    if (Math.min(a.y, b.y) - h > 0.22 * Math.max(8, l) && Math.min(a.y, b.y) - h > 0.5 * v) return 'circ';
    if (v < 0.35 * l) return 'plat'; return (b.x - a.x) * (b.y - a.y) < 0 ? 'aigu' : 'grave';
  }
  var DIT_ACCENT = { aigu: 'Ici, c’est un accent aigu : il part d’en haut à droite.', grave: 'Ici, c’est un accent grave : il part d’en haut à gauche.', circ: 'Ici, c’est un accent circonflexe : un petit chapeau pointu.' };
  function juge(c) {
    var U = [], i, p = c.p; for (i = 0; i < p.length; i += 3) U.push({ x: p[i], y: p[i + 1] });
    var tl = tol(), lim = limites(), E, r, cible = T.ti, Lu = longueur(U);
    // quel trait ? Dans les gestes libres (la pluie, les bulles), n'importe lequel de ceux qui restent
    if (T.libre) {
      var mieux = -1, dm = 1e9;
      for (i = 0; i < F.traits.length; i++) if (!T.faits[i]) { var a = F.traits[i].pts, d = Math.min(dist(U[0], a[0]), dist(U[0], a[a.length - 1])); if (d < dm) { dm = d; mieux = i; } }
      // un trait commencé puis lâché en route se reprend là où il s'est arrêté (avant, on le faisait recommencer du début)
      if (!(T.pos > 0 && !T.faits[T.ti] && dist(U[0], T.att[0]) <= dm)) { cible = mieux; T.ti = cible; T.att = F.traits[cible].pts; T.pos = 0; }
    }
    E = attenduDe(cible);
    if (E.length < 2) {                  // un point à poser
      var cu = milieu(U), rayon = Math.max(tl * 1.3, 34) + (T.phase === 'pointille' ? 0 : 40);
      if (dist(cu, E[0]) <= rayon && Lu <= Math.max(70, 26 / G.k)) return { ok: true, complet: true, d: dist(cu, E[0]) * 0.4, t: { x: 0, y: 0 }, pts: [cu] };
      return { ok: false, raison: 'point' };
    }
    var petitTrait = (E.length - 1) * PAS * G.k < 34, signe = F.traits[cible];
    if (age === '9' && T.phase !== 'pointille' && signe.g === 'ap' && E.length > 3 && hautBas(E).bas < -105 && Lu * G.k >= 5) {      // un accent (la barre du t, elle, est à -100)
      var ac = quelAccent(E), av = quelAccent(U); if (ac !== 'plat' && av !== ac) return { ok: false, raison: 'accent', faux: av !== 'plat', texte: DIT_ACCENT[ac] };
    }
    if (Lu < (petitTrait ? 3 / G.k : Math.max(10, 7 / G.k))) return { ok: false, raison: 'rien' };
    if (petitTrait) {                    // un tout petit trait à l'écran (barre du t, accent) : sa place et son sens suffisent
      var cE = milieu(E), cU = milieu(U), sE = { x: E[E.length - 1].x - E[0].x, y: E[E.length - 1].y - E[0].y }, sU = { x: U[U.length - 1].x - U[0].x, y: U[U.length - 1].y - U[0].y };
      if (dist(cE, cU) <= tl + Math.max(lim.x, lim.y) * 0.6 && Lu * G.k < 80) {
        if (Math.hypot(sE.x, sE.y) > 30 && Lu * G.k > 9 && sE.x * sU.x + sE.y * sU.y < 0) return { ok: false, raison: 'sens' };
        return { ok: true, complet: true, d: dist(cE, cU) * 0.5, t: { x: 0, y: 0 } };
      }
    }
    var S = seuils(), relache = 1 + 0.12 * Math.min(3, T.essais), Sr = { dir: S.dir / relache, p90: S.p90, deb: S.deb, fin: S.fin, boite: S.boite };
    // 1. le trait entier, à sa taille près ; 2. sinon, peut-être seulement son début (le crayon levé en route)
    r = forme(U, E, lim, S.ech); T.vu = { d: r.d, p90: r.p90, dir: r.dir, deb: r.deb, fin: r.fin, boite: r.boite, ratio: r.ratio, s: r.s, tl: tl };
    var bon = bonne(r, tl, Sr, true) && r.ratio > S.long[0] && r.ratio < S.long[1];      // la longueur : une main qui tremble allonge le trait, un gribouillage le double
    if (!bon) {                          // un morceau seulement : il doit alors bien suivre le chemin, plus près qu'un trait entier
      var rp = debutDe(U, E, lim);
      if (rp && (rp.j === E.length - 1 ? bonne(rp, tl, Sr, true) && rp.ratio > 0.55 && rp.ratio < 1.8 : bonne(rp, 0.7 * tl, Sr, true) && rp.ratio > 0.7 && rp.ratio < 1.45)) { r = rp; bon = true; }
    }
    var corde = { x: E[r.j].x - E[0].x, y: E[r.j].y - E[0].y }, cu2 = { x: U[U.length - 1].x - U[0].x, y: U[U.length - 1].y - U[0].y };
    var envers = Math.hypot(corde.x, corde.y) > 30 && (corde.x * cu2.x + corde.y * cu2.y) < 0;
    if (envers) bon = false;
    var pg = piege(U, bon && !envers ? r : null, tl, lim, S); if (pg) return { ok: false, raison: 'piege', faux: true, texte: F.q.pieges[pg] };
    if (bon && r.tourne && T.essais < 2) return { ok: false, raison: 'sens', texte: 'Tu tournes dans le mauvais sens. Regarde bien le geste, puis à toi.' };
    if (bon) {
      var note = r.d + 0.8 * tl * Math.abs(1 - r.s);                     // pour les étoiles : l'écart, et la taille si elle n'y est pas
      if (r.j === E.length - 1) {
        var lg = T.lignes < 2 ? lignes(U, E) : '';
        if (lg) return { ok: false, raison: 'ligne', texte: lg };
        if (petit() && T.phase !== 'pointille' && F.genre !== 'geste' && T.lignes < 1) { var hu = hautBas(U), he = hautBas(E); if (he.bas - he.haut > 200 && (hu.bas - hu.haut) < 0.6 * (he.bas - he.haut)) return { ok: false, raison: 'ligne', texte: 'Plus grand ! De la ligne du bas jusqu’à la ligne du haut.' }; }
        return { ok: true, complet: true, d: note, t: r.t };
      }
      // l'enfant a levé le crayon en chemin : on garde ce morceau s'il est assez long, et on repart de là
      if (E.length * PAS >= 200 && r.j * PAS >= Math.max(50, 0.08 * E.length * PAS)) return { ok: true, complet: false, d: note, t: r.t, j: r.j };
      return { ok: false, raison: 'bout' };
    }
    // pourquoi ça ne va pas : à l'envers ? un autre trait d'abord ? la bonne forme mal posée ou pas à la bonne taille ? ou la forme ?
    var Er = E.slice().reverse(), large = { x: lim.x + tl, y: lim.y + tl }, rr = forme(U, Er, large, S.ech);
    if (envers || (rr.d <= tl * 1.1 && rr.dir >= S.dir && rr.d < r.d * 0.8)) return { ok: false, raison: 'sens' };
    if (!T.libre) for (i = T.ti + 1; i < F.traits.length; i++) { var Ek = attenduDe(i); if (Ek.length > 1 && dist(U[0], Ek[0]) < dist(U[0], E[0])) { var rk = forme(U, Ek, lim, S.ech); if (bonne(rk, tl, S, true)) return { ok: false, raison: 'ordre' }; } }
    var rl = forme(U, E, { x: 1e9, y: 1e9 }, 'libre');
    if (rl.d <= tl && rl.dir >= S.dir && rl.p90 <= S.p90 * tl && rl.ratio > 0.4 && rl.ratio < 2.2) {
      if (estCur()) { var l2 = lignes(U, E); if (l2) return { ok: false, raison: 'ligne', texte: l2 }; }
      if (dist(U[0], E[0]) > Math.max(lim.x, lim.y) + tl * 1.2) return { ok: false, raison: 'depart', texte: ou(E) };
      if (rl.s > 1.3 || rl.sy > 1.3) return { ok: false, raison: 'taille', texte: petit() ? 'C’est ça ! Mais plus grand, sur tout le chemin.' : 'C’est la bonne forme, mais trop petite. Regarde les lignes.' };
      if (rl.s < 0.77 || rl.sy < 0.77) return { ok: false, raison: 'taille', texte: petit() ? 'C’est ça ! Mais moins grand, reste sur le chemin.' : 'C’est la bonne forme, mais trop grande. Regarde les lignes.' };
    }
    if (dist(U[0], E[0]) > Math.max(lim.x, lim.y) + tl * 1.2 && dist(U[0], E[0]) > 0.3 * Lu) return { ok: false, raison: 'depart', texte: ou(E) };
    if (r.ratio <= 0.55) return { ok: false, raison: 'bout' };
    return { ok: false, raison: 'forme' };
  }

  // ---------- le crayon sur la page ----------
  var course = null, dernierStylet = -1e9;
  function ici(ev, r) { return { x: (ev.clientX - r.left - G.ze.x) / G.k, y: (ev.clientY - r.top - G.ze.y) / G.k }; }
  function ajoute(ev, r) {
    var c = course, p = ici(ev, r), n = c.p.length, lx = c.p[n - 3], ly = c.p[n - 2], d = Math.hypot(p.x - lx, p.y - ly) * G.k;
    if (d < 0.8) return 0;
    var dt = Math.max(1, ev.timeStamp - c.t), v = d / dt, e;
    c.t = ev.timeStamp;
    if (ev.pointerType === 'pen' && ev.pressure > 0 && ev.pressure !== 0.5) e = 0.55 + 0.9 * ev.pressure;
    else if (!petit()) e = 0.95 + 0.33 * (p.y - ly) * G.k / d - Math.min(0.16, v * 0.08);   // la plume : des pleins en descendant, des déliés en montant
    else e = 1.12 - Math.min(0.34, v * 0.16);                           // le feutre : le trait s'affine un peu quand la main va vite
    e = c.e + (e - c.e) * 0.35; c.e = e;
    // on ne dessine que le petit bout nouveau
    var k = G.k, ox = G.ze.x, oy = G.ze.y, ax = ox + lx * k, ay = oy + ly * k, bx = ox + p.x * k, by = oy + p.y * k, nx = (ax + bx) / 2, ny = (ay + by) / 2;
    c2.strokeStyle = T.couleur; c2.lineCap = c2.lineJoin = 'round'; c2.lineWidth = G.trait * e;
    c2.beginPath(); c2.moveTo(c.mx, c.my); c2.quadraticCurveTo(ax, ay, nx, ny); c2.stroke(); c.mx = nx; c.my = ny;
    c.p.push(p.x, p.y, e); c.long += d;
    return d;
  }
  function duDepart(p) {                 // à quelle distance d'un départ possible ce contact se pose-t-il ?
    var m = 1e9, i, E;
    if (T.libre) { for (i = 0; i < F.traits.length; i++) if (!T.faits[i]) m = Math.min(m, dist(p, F.traits[i].pts[0])); }
    E = attenduDe(T.ti); if (E && E.length) m = Math.min(m, dist(p, E[0]));
    return m;
  }
  toile.addEventListener('pointerdown', function (ev) {
    if (!T || T.fini || (ev.pointerType === 'mouse' && ev.button !== 0)) return;
    if (T.montre) { ev.preventDefault(); audio(); cacheTout(); return; }      // le doigt posé pour écrire cache la phrase
    if (ev.pointerType === 'pen') dernierStylet = ev.timeStamp;
    // la paume : un doigt qui se pose pendant ou juste après le stylet, ou un contact très large, n'écrit pas
    if (ev.pointerType === 'touch' && (ev.timeStamp - dernierStylet < 1500 || ev.width > 64 || ev.height > 64)) return;
    var r = toile.getBoundingClientRect(), p = ici(ev, r);
    if (course) {
      // le stylet l'emporte sur un doigt ; et un doigt posé qui ne bouge pas (la main qui tient la tablette, le bord de la paume)
      // laisse la place au doigt qui arrive pour écrire, s'il se pose plus près du départ que lui. Sinon, un second contact
      // pendant le tracé est ignoré (l'enfant qui réfléchit, le doigt sur le point vert, puis pose sa paume).
      if ((ev.pointerType === 'pen' && course.type === 'touch') || (ev.pointerType === 'touch' && course.type === 'touch' && course.long < 14 && ev.timeStamp - course.t0 > 180 &&
        duDepart(p) < duDepart({ x: course.p[0], y: course.p[1] }))) { course = null; encre(); } else return;
    }
    ev.preventDefault(); audio(); stopDemo(); clearTimeout(minuterie); conseil('');
    try { toile.setPointerCapture(ev.pointerId); } catch (e) { }
    course = { id: ev.pointerId, type: ev.pointerType, p: [p.x, p.y, 1], e: 1, long: 0, t: ev.timeStamp, t0: ev.timeStamp, mx: G.ze.x + p.x * G.k, my: G.ze.y + p.y * G.k, r: r };
    c2.fillStyle = T.couleur; c2.beginPath(); c2.arc(course.mx, course.my, G.trait * 0.5, 0, 6.3); c2.fill();
  });
  toile.addEventListener('pointermove', function (ev) {
    if (!course || ev.pointerId !== course.id) return;
    ev.preventDefault();
    var l = ev.getCoalescedEvents ? ev.getCoalescedEvents() : [], i, d = 0, t0 = course.t; if (!l.length) l = [ev];
    for (i = 0; i < l.length; i++) d += ajoute(l[i], course.r);
    crayon(d / Math.max(1, ev.timeStamp - t0) * 0.1);
  });
  function leve(ev) {
    if (!course || ev.pointerId !== course.id) return;
    var c = course; course = null; crayon(0);
    if (ev.type === 'pointercancel') { encre(); return; }
    var n = c.p.length; c2.strokeStyle = T.couleur; c2.lineWidth = G.trait * c.e; c2.beginPath(); c2.moveTo(c.mx, c.my); c2.lineTo(G.ze.x + c.p[n - 3] * G.k, G.ze.y + c.p[n - 2] * G.k); c2.stroke();
    var v = juge(c);
    if (v.ok) return reussi(c, v);
    if (v.raison === 'rien') {           // un simple tapotement : ce n'est pas une faute, mais l'enfant ne sait peut-être pas quoi faire : on lui montre
      encre(); T.taps = (T.taps || 0) + 1; T.aides++;
      if (T.taps >= 2) conseil(petit() ? 'Pose ton doigt sur le point vert, et glisse sans le lever.' : 'Pose ton doigt ou ton stylet sur le point vert, puis glisse pour écrire.');
      if (parLettre()) { if (T.taps >= 2) { T.indice = true; guides(); } return; }
      minuterie = setTimeout(demoTrait, 350); return;
    }
    // pas encore : l'encre pâlit, un conseil, et on remontre le bon geste. Jamais de punition.
    T.essais++; T.fautes++; T.aides++; T.taps = 0; if (v.raison === 'ligne') T.lignes++; T.raison = v.raison; faitPalir(c.p); SON.doux(); bilan.fautes++; if (v.faux) bilan.faux = true;
    if (F.q && parLettre() && !v.texte && v.raison === 'forme') v.texte = 'Pas tout à fait. ' + F.q.aide;
    conseil(v.texte || { point: 'Pose juste un petit point, ici.', ordre: 'Pas encore celui-là : d’abord le trait du point vert.', sens: 'Dans l’autre sens ! Regarde bien, puis à toi.',
      depart: 'Pars du point vert.', bout: 'Continue jusqu’au bout du chemin.', forme: T.phase === 'pointille' ? 'Presque ! Suis bien le chemin.' : 'Presque ! Regarde encore le geste.' }[v.raison]);
    if (parLettre()) { if (T.essais >= 2) { T.indice = true; bilan.faux = true; guides(); } return; }
    minuterie = setTimeout(demoTrait, 500);
  }
  toile.addEventListener('pointerup', leve); toile.addEventListener('pointercancel', leve);
  toile.addEventListener('contextmenu', function (e) { e.preventDefault(); });
  page.addEventListener('touchmove', function (e) { e.preventDefault(); }, { passive: false });

  function reussi(c, v) {
    var poids = Math.max(20, c.long / G.k), q = Math.max(0, 1 - v.d / tol());
    T.somme += q * poids; T.poids += poids; T.raison = 'ok'; T.essais = 0; T.lignes = 0; T.taps = 0; T.indice = false;
    T.encres.push({ p: c.p, c: T.couleur });
    if (T.phase !== 'pointille') { T.dec.x += v.t.x * -1; T.dec.y += v.t.y * -1; }   // la suite se pose là où l'enfant a vraiment écrit
    if (!v.complet) {                    // un morceau du fil : on repart d'où l'on s'est arrêté
      T.att = T.att.slice(v.j); T.pos += v.j; SON.suite(); guides(); cases(); return;
    }
    if (T.libre) { T.faits[T.ti] = 1; var reste = -1, i; for (i = 0; i < F.traits.length; i++) if (!T.faits[i] && reste < 0) reste = i; if (reste < 0) return ficheFinie(); T.ti = reste; T.att = F.traits[reste].pts; T.pos = 0; SON.trait(Object.keys(T.faits).length); guides(); return; }
    T.ti++; T.pos = 0;
    if (T.ti >= F.traits.length) return ficheFinie();
    T.att = F.traits[T.ti].pts; SON.trait(T.ti - 1); guides(); cases();
  }
  function simplifie(p, eps) {           // garde peu de points pour le carnet
    var pts = [], i; for (i = 0; i < p.length; i += 3) pts.push({ x: p[i] - T.dec0.x, y: p[i + 1] - T.dec0.y });
    if (pts.length < 3) return pts;
    var keep = [], pile = [[0, pts.length - 1]], a, b, d, dm, im, s; keep[0] = keep[pts.length - 1] = true;
    while ((s = pile.pop())) {
      // (un rond refermé pile sur son départ : on mesure alors l'écart au point, sans quoi il ne restait que deux points dans le carnet)
      a = pts[s[0]]; b = pts[s[1]]; dm = 0; im = -1; var l = dist(a, b) || 1;
      for (i = s[0] + 1; i < s[1]; i++) { d = dist(a, b) < 0.5 ? dist(a, pts[i]) : Math.abs((b.x - a.x) * (a.y - pts[i].y) - (a.x - pts[i].x) * (b.y - a.y)) / l; if (d > dm) { dm = d; im = i; } }
      if (dm > eps) { keep[im] = true; pile.push([s[0], im], [im, s[1]]); }
    }
    return pts.filter(function (q, k) { return keep[k]; });
  }
  function ficheFinie() {
    T.fini = true; stopDemo(); guides(); cases();
    var q = T.poids ? T.somme / T.poids : 0.5, et = q > 0.62 && T.fautes < 2 ? 3 : q > 0.4 || T.fautes < 2 ? 2 : 1, derniere = iPhase === etape.phases.length - 1;
    T.dec0 = { x: 0, y: 0 };
    var traces = T.encres.map(function (e) { var o = []; simplifie(e.p, 2).forEach(function (p) { o.push(Math.round(p.x), Math.round(p.y)); }); return o; });
    var cleC = etape.id + '/' + F.id, vieux = etat.carnet[age][cleC], rg = rangPhase(T.phase), noteC = { t: traces, e: et, c: T.couleur, p: T.phase, r: rg };
    // le carnet garde la plus belle : d'abord celle écrite le plus « tout seul », puis la mieux notée
    if (!vieux || rg > (vieux.r || 0) || (rg === (vieux.r || 0) && et >= vieux.e)) { etat.carnet[age][cleC] = noteC; }
    if (derniere) { ecrits.push({ f: F, n: noteC }); etat.cours[age][etape.id] = rang + 1; etat.ecrit[age][etape.id] = (etat.ecrit[age][etape.id] || 0) + 1; rendCompte(); }      // avant garde() : le moteur sait alors que ce jeu dit lui-même ses réussites
    garde();
    document.body.classList.add('bravo'); SON.bravo(); conseil('');
    [].forEach.call($('etoiles').children, function (i, k) { i.className = k < et ? 'ok' : ''; });
    if (F.q) { etiquette(); dis(F.q.oui); }      // la règle : elle se lit et s'entend avant la suite ; « Passer » n'attend pas
    minuterie = setTimeout(function () { avance(false); }, F.q ? 4200 : CALME ? 1900 : 1500);
  }
  function avance(passe) {
    clearTimeout(minuterie); document.body.classList.remove('bravo');
    if (passe && !T.fini) { iPhase = etape.phases.length; }               // « Passer » : on saute cette fiche, sans rien noter
    else iPhase++;
    if (iPhase >= etape.phases.length) {
      iPhase = 0; rang++; etat.cours[age][etape.id] = rang; garde();
      if (rang >= liste.length) return finEtape((etat.ecrit[age][etape.id] || 0) < Math.ceil(liste.length / 2));   // un bon point se mérite : au moins la moitié de la page écrite
    }
    lance();
  }

  // ---------- la fin d'une étape ----------
  function finEtape(rienEcrit) {
    etat.cours[age][etape.id] = 0;
    if (rienEcrit) { garde(); return sommaire(); }
    ecran('fin'); consigne('Bravo !', etape.titre);
    var deja = etat.fait[age][etape.id]; etat.fait[age][etape.id] = (deja || 0) + 1; garde();
    var d = new Date();
    $('date').textContent = d.toLocaleDateString('fr-FR', { weekday: 'long', day: 'numeric', month: 'long' }).replace(/^./, function (c) { return c.toUpperCase(); });
    $('finTitre').textContent = etape.prenom ? 'C’est moi, ' + etat.prenom + ' !' : etape.titre;
    var s = ''; ecrits.forEach(function (o) { s += mini(o.f, o.n.t, o.n.c, 'ecrit'); });
    $('lignes').innerHTML = s;
    var adresse = '';
    try { if (window.Paquet && typeof window.Paquet.donner === 'function') adresse = window.Paquet.donner(petit() ? '4' : '7', 'ecriture-' + age + '-' + etape.id) || ''; } catch (e) { }
    $('cadeau').hidden = !adresse; $('range').hidden = !!adresse; if (adresse) $('cadeau').href = adresse;
    var idx = M.ETAPES[age].indexOf(etape); $('etapeSuivante').textContent = idx < M.ETAPES[age].length - 1 ? 'La page suivante' : 'Retour aux pages';
    SON.fete(); confettis();
    if (parle()) dis('Bravo ! Tu as gagné un bon point. Touche le gros bouton pour continuer.');
  }
  function confettis() {
    if (CALME) return; var s = '', i, cs = FEUTRES.concat(['#f6c453', '#1f2f9c']);
    for (i = 0; i < 40; i++) s += '<i style="left:' + (Math.random() * 100) + '%;background:' + cs[i % cs.length] + ';animation-duration:' + (2.2 + Math.random() * 2.2) + 's;animation-delay:' + (Math.random() * 0.7) + 's"></i>';
    $('confettis').innerHTML = s; setTimeout(function () { $('confettis').innerHTML = ''; }, 5600);
  }
  $('etapeSuivante').addEventListener('click', function () {
    audio(); SON.clic(); var l = M.ETAPES[age], i = l.indexOf(etape);
    if (i < 0 || i >= l.length - 1) return sommaire();
    var e = l[i + 1]; if (e.prenom && !etat.prenom) ecranPrenom(e); else ouvre(e);
  });
  $('finCarnet').addEventListener('click', function () { audio(); SON.clic(); carnet(); });

  // ---------- le carnet des plus belles lettres ----------
  function carnet() {
    ecran('carnet'); var c = etat.carnet[age], n = Object.keys(c).length, s = '';
    consigne('Mon carnet', n ? n + (n > 1 ? ' belles écritures' : ' belle écriture') : joueur() ? '' : age + ' ans');
    if (!n) s = '<p class="vide">Ton carnet est tout neuf. Dès que tu écris une lettre, la plus belle vient se ranger ici.</p>';
    M.ETAPES[age].forEach(function (e) {
      var fs = fichesDe(e).filter(function (f) { return c[e.id + '/' + f.id]; }); if (!fs.length) return;
      s += '<div class="feuillet"><h3>' + e.titre + '</h3><div class="rangee">';
      fs.forEach(function (f) { var o = c[e.id + '/' + f.id]; s += '<figure>' + mini(f, o.t, o.c, 'ecrit') + '<figcaption><span class="et" aria-label="' + o.e + ' sur 3">' + '<i></i><i></i><i></i>'.slice(0, o.e * 7) + '</span>' + ({ pointille: 'repassé', cote: 'copié', memoire: 'tout seul', dictee: 'dictée', question: 'trouvé', copie: 'de mémoire' }[o.p] || '') + '</figcaption></figure>'; });
      s += '</div></div>';
    });
    $('feuillets').innerHTML = s;
  }

  var redim = 0;
  window.addEventListener('resize', function () {
    clearTimeout(redim); redim = setTimeout(function () { if (document.body.dataset.ecran === 'ecrire' && F && T) { course = null; stopDemo(); if (F.genre === 'geste' && !T.fini) { lance(); return; } mesure(); dessine(); consigne(nomFiche(F), consignePhase()); } }, 120);
  });

  // pour les essais automatiques : où tracer (en pixels de la page) et où en est le jeu
  window.CahierEcriture = {
    attendu: function (i) {
      if (!F || !T || T.fini) return null; var r = toile.getBoundingClientRect(), k = i === undefined ? T.ti : i;
      return attenduDe(k).map(function (p) { var q = px(p); return { x: q.x + r.left, y: q.y + r.top }; });
    },
    etat: function () {
      return { ecran: document.body.dataset.ecran, age: age, etape: etape && etape.id, fiche: F && F.id, rang: rang, nb: liste.length, phase: T && T.phase, ti: T && T.ti, pos: T && T.pos, traits: F && F.traits.length, fini: T && T.fini,
        raison: T && T.raison, vu: T && T.vu, libre: T && T.libre, faits: T && Object.keys(T.faits).length, k: G.k, empile: G.empile, conseil: $('conseil').hidden ? '' : $('conseil').textContent, fautes: T && T.fautes, aides: T && T.aides, q: F && F.q, txt: F && F.txt, montre: T && T.montre, faux: bilan.faux, mots: F && F.lettres };
    },
    serie: function () { return M.ETAPES[age].map(function (e) { return e.id; }); },
    garde: function () { return JSON.parse(JSON.stringify(etat)); },
    piege: function (mot) { return M.mot(mot).traits.map(function (t) { var r = toile.getBoundingClientRect(); return t.pts.map(function (p) { var q = px(p); return { x: q.x + r.left, y: q.y + r.top }; }); }); },
    // ouvre directement une fiche (âge, page, rang, phase) : pour outils/traces.js et outils/jouer.js
    va: function (a, id, r, ph) { age = String(a); document.body.dataset.age = petit() ? '4' : '7'; etape = M.ETAPES[age].filter(function (e) { return e.id === id; })[0]; liste = fichesDe(etape); ecrits = []; rang = r || 0; iPhase = ph || 0; ecran('ecrire'); lance(); return liste.length; }
  };

  majMain(); accueil();
})();
