// La boîte à mélodies : le jeu. La musique et les règles sont dans donnees.js, les sons dans sons.js, les dessins dans dessins.js.
// Ici : les écrans, le doigt, la souris et le clavier, le lecteur (le son et l'image avancent ensemble), la voix,
// et un petit moteur par sorte de manche (T.choix, T.ecoute, T.peigne, T.paires, T.atelier…). Rien ne sort du navigateur.
(function () {
  'use strict';
  var M = window.Melodies, S = window.Sons, D = window.Dessins, NB = '\u00a0';
  var $ = function (s, d) { return (d || document).querySelector(s); };
  var $$ = function (s, d) { return Array.prototype.slice.call((d || document).querySelectorAll(s)); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)');
  var GRAINE = (/[?&]graine=(\d+)/.exec(location.search) || [])[1];   // ?graine=3 : toujours les mêmes tirages (pour les essais)
  var PRESSE = /[?&]presse\b/.test(location.search);                  // ?presse : tout va vite (pour les essais automatiques)
  var CLE = 'melodies-v1';
  var scene = $('#scene'), bas = $('#bas'), corps = $('#corps');
  var age = 4, activites = [], jeu = { k: 0, i: 0, m: null, manches: [], erreurs: 0, T: null, parle: '', bloque: false, vu: false, oreille: false };

  /* ───────── ce qu'on retient (dans ce navigateur seulement) ───────── */
  var memo = { fait: { 4: [], 7: [], 9: [] }, etoiles: { 4: {}, 7: {}, 9: {} }, or: { 4: {}, 7: {}, 9: {} }, paquets: {}, airs: { 4: [], 7: [], 9: [] }, boite: { 4: null, 7: null, 9: null }, brouillon: { 4: null, 7: null, 9: null }, muet: false, aveugle: false };
  function objet(x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; }
  try {
    var lu = objet(JSON.parse(localStorage.getItem(CLE) || '{}'));
    [4, 7, 9].forEach(function (a) {
      var ids = M.compte(a).map(function (x) { return x.id; }), f = objet(lu.fait)[a], e = objet(objet(lu.etoiles)[a]), o = objet(objet(lu.or)[a]), t = objet(lu.airs)[a];
      memo.fait[a] = ids.filter(function (id) { return Array.isArray(f) && f.indexOf(id) >= 0; });
      memo.fait[a].forEach(function (id) { var v = +e[id]; memo.etoiles[a][id] = v >= 1 && v <= 3 ? Math.round(v) : 1; if (o[id]) memo.or[a][id] = 1; });
      memo.airs[a] = (Array.isArray(t) ? t : []).slice(0, M.TIROIRS).map(function (x) { return M.airPropre(x, a); });
      memo.boite[a] = M.airPropre(objet(lu.boite)[a], a); memo.brouillon[a] = M.airPropre(objet(lu.brouillon)[a], a);
    });
    memo.paquets = objet(lu.paquets); memo.muet = !!lu.muet; memo.aveugle = !!lu.aveugle;
  } catch (e) { /* mode privé ou mémoire abîmée : le jeu marche quand même */ }
  function noter() { try { localStorage.setItem(CLE, JSON.stringify(memo)); return true; } catch (e) { return false; } }

  // La série suit l'enfant : la porte ouvre la 4 ou la 7 ; la 9 (grands.js) s'ouvre quand le niveau est là, ou quand la 7 est finie.
  var JR = window.Joueurs;
  function joueur() { try { return JR && JR.difficulte && JR.actif() || null; } catch (e) { return null; } }
  function cran() { return joueur() ? JR.difficulte() : 0; }
  function serieDe(p) { return p === 7 && joueur() && (cran() >= 8.8 || finie(7) || cran() >= 8.2 && memo.fait[9].length) ? 9 : p; }

  /* ───────── le son : rien ne démarre avant un toucher ───────── */
  var ctx = null, table = null;
  function audio() {
    if (!ctx) {
      var A = window.AudioContext || window.webkitAudioContext;
      if (A) { try { ctx = new A(); table = S.table(ctx); volume(); if (navigator.audioSession) navigator.audioSession.type = 'playback'; } catch (e) { ctx = null; } }
    }
    if (ctx && ctx.state !== 'running' && ctx.resume) { var p = ctx.resume(); if (p && p.catch) p.catch(function () { /* au prochain toucher */ }); }
  }
  function volume() { if (table) table.volume.gain.setTargetAtTime(memo.muet ? 0 : 0.55, ctx.currentTime, 0.02); }
  function effet(nom) { if (ctx && !memo.muet) S.EFFETS[nom](ctx, table.entree, ctx.currentTime + 0.01); }
  function une(timbre, m, d, vol) { if (ctx && !memo.muet) S.note(ctx, table.entree, timbre, m, ctx.currentTime + 0.01, d || 0.4, vol === undefined ? 0.8 : vol); }

  // Le lecteur : une seule musique à la fois. Les sons sont posés d'avance sur l'horloge du son, l'image suit avec des minuteries.
  var lecture = null;
  function stop() {
    if (!lecture) return;
    var l = lecture; lecture = null; l.min.forEach(clearTimeout);
    if (l.g) { l.g.gain.cancelScheduledValues(ctx.currentTime); l.g.gain.setTargetAtTime(0, ctx.currentTime, 0.03); setTimeout(function () { l.g.disconnect(); }, 400); }
    $('#ecouter').classList.remove('joue'); $$('.b.on, .joue-la').forEach(function (e) { e.classList.remove('on', 'joue-la'); });
  }
  // o : { bpm, timbre, vol, basse: [{ m, t, d }], sur: fonction(i) à chaque note, fin, tic: fonction(i) → vrai si la note manque }
  function joue(air, o) {
    stop();
    var temps = 60 / (o.bpm || 112), t = 0, l = { min: [], g: null, fin: o.fin }, t0 = ctx ? ctx.currentTime + 0.07 : 0, vite = PRESSE ? 0.06 : 1;
    lecture = l; $('#ecouter').classList.add('joue');
    if (ctx) { l.g = ctx.createGain(); l.g.connect(table.entree); }
    air.forEach(function (n, i) {
      var quand = t * temps;
      if (n.m !== null) {
        var absent = o.tic && o.tic(i);
        if (l.g && absent) S.EFFETS.tic(ctx, l.g, t0 + quand); else if (l.g) S.note(ctx, l.g, o.timbre || 'boite', n.m, t0 + quand, n.d * temps, (o.vol || 1) * 0.8);
        if (o.sur && !absent) l.min.push(setTimeout(function () { if (lecture === l) o.sur(i, n.d * temps * 1000 * vite); }, (quand * 1000 + 70) * vite));
      }
      t += n.d;
    });
    (o.basse || []).forEach(function (b) { if (l.g) S.note(ctx, l.g, o.basseTimbre || 'guitare', b.m, t0 + b.t * temps, b.d * temps, 0.55); });
    l.min.push(setTimeout(function () { if (lecture !== l) return; lecture = null; $('#ecouter').classList.remove('joue'); if (o.fin) o.fin(); }, (t * temps * 1000 + 260) * vite));
  }
  function accomp(nom, duree) {              // un accompagnement répété sous l'air : [{ m, t, d }]
    var r = [], t;
    for (t = 0; t < duree; t += 4) M.ACCOMP[nom].pas.forEach(function (p) { if (t + p[1] < duree) p[0].forEach(function (m) { r.push({ m: m, t: t + p[1], d: Math.min(p[2], duree - t - p[1]) }); }); });
    return r;
  }

  /* ───────── la voix ───────── */
  var voix = null, parole = 0;
  function choisirVoix() { if (!window.speechSynthesis) return; var v = speechSynthesis.getVoices().filter(function (x) { return /^fr/i.test(x.lang); }); voix = v.filter(function (x) { return /fr[-_]FR/i.test(x.lang); })[0] || v[0] || null; }
  function pourVoix(t) { return String(t).replace(/<[^>]+>/g, ' ').replace(/[«»]/g, '').replace(/\u00a0/g, ' ').replace(/\bA, A, B, A\b/, 'A. A. B. A').replace(/\bA, B, B, A\b/, 'A. B. B. A'); }
  function taire() { parole++; if (window.speechSynthesis) { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } } }
  // dit la phrase, puis appelle « apres » (même sans voix, même si le navigateur oublie de prévenir)
  function parler(txt, apres) {
    taire();
    var n = parole, fini = false, u;
    function suite() { if (fini || n !== parole) return; fini = true; if (apres) apres(); }
    if (PRESSE || memo.muet || !window.speechSynthesis || !txt) { if (apres) setTimeout(suite, PRESSE ? 10 : memo.muet && age !== 4 ? 1200 : 700); return; }
    try {
      u = new SpeechSynthesisUtterance(window.Langues && Langues.dit ? Langues.dit(txt, pourVoix(txt)) : pourVoix(txt)); u.lang = 'fr-FR'; u.rate = age === 4 ? 0.9 : 0.97; u.pitch = 1.1; u.volume = 0.9; if (voix) u.voice = voix;
      var parti = false; u.onstart = function () { parti = true; }; u.onend = suite; u.onerror = suite;
      parler.garde = u; speechSynthesis.speak(u);
      setTimeout(function () { if (!parti && !speechSynthesis.speaking) suite(); }, 1500); setTimeout(suite, 2500 + txt.length * 95);
    } catch (e) { setTimeout(suite, 700); }
  }

  /* ───────── petits outils ───────── */
  var minuteries = [], tour = 0;
  function plusTard(f, ms) { var t = tour, id = setTimeout(function () { if (t === tour) f(); }, PRESSE ? Math.min(ms, 60) : ms); minuteries.push(id); return id; }
  function toutArreter() { tour++; minuteries.forEach(clearTimeout); minuteries = []; stop(); taire(); jeu.T = null; jeu.bloque = false; }
  function relance(e, cl) { if (!e || !e.classList) return; e.classList.remove(cl); void e.getBoundingClientRect(); e.classList.add(cl); }
  function eclats(x, y, k) {
    if (CALME.matches) return;
    for (var i = 0; i < k; i++) {
      var e = document.createElement('i'), a = Math.random() * 6.283, r = 50 + Math.random() * 120;
      e.className = 'eclat' + (i % 3 ? '' : ' carre'); e.style.left = x + 'px'; e.style.top = y + 'px'; e.style.background = D.COULEURS[i % D.COULEURS.length];
      e.style.setProperty('--dx', Math.round(Math.cos(a) * r) + 'px'); e.style.setProperty('--dy', Math.round(Math.sin(a) * r - 40) + 'px');
      document.body.appendChild(e); setTimeout(function (z) { z.remove(); }, 900, e);
    }
  }
  function attr(s) { return String(s).replace(/&/g, '&amp;').replace(/"/g, '&quot;').replace(/</g, '&lt;'); }
  function maj(s) { return s.charAt(0).toUpperCase() + s.slice(1); }
  function im(nom, cl) { return '<span class="im' + (cl ? ' ' + cl : '') + '">' + D.un(nom) + '</span>'; }
  function place() { return { W: Math.max(60, scene.clientWidth), H: Math.max(60, scene.clientHeight) }; }
  var OK = '<svg class="ok" viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.500l4.500 4.500L19 7.500" fill="none"/></svg>';
  var LIRE = '<svg class="lire" viewBox="0 0 24 24" aria-hidden="true"><path d="M8 5.500v13l11-6.500z"/></svg>';
  var ARRET = '<svg class="lire" viewBox="0 0 24 24" aria-hidden="true"><rect x="6.500" y="6.500" width="11" height="11" rx="2"/></svg>';
  var ETOILE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2.500l2.900 6.200 6.800.8-5 4.700 1.300 6.700-6-3.400-6 3.400 1.300-6.700-5-4.700 6.800-.8z"/></svg>';
  function etoiles(n) { return '<span class="etoiles" aria-hidden="true">' + [1, 2, 3].map(function (x) { return '<i' + (x <= n ? '' : ' class="vide"') + '>' + ETOILE + '</i>'; }).join('') + '</span>'; }

  /* ───────── les écrans ───────── */
  function montrer(id) {
    ['accueil', 'etabli', 'jeu', 'fete'].forEach(function (s) { $('#' + s).hidden = s !== id; });
    document.body.dataset.ecran = id;
    $('#reecouter').hidden = id !== 'etabli' || age !== 4 || !window.speechSynthesis;
    $('#maison').hidden = id === 'accueil'; $('#ou').hidden = id !== 'jeu';
    $('#maison').setAttribute('aria-label', id === 'etabli' ? 'Revenir à l’accueil' : 'Revenir à l’établi');
    $('#yeux').hidden = !(id === 'jeu' && jeu.m && jeu.m.oreille);
  }
  function estFait(m) { return memo.fait[age].indexOf(m.id) >= 0; }
  function pieces(a) {
    var p = a === 4 ? { roue: 1, clochettes: 0, sansCloches: 1 } : {};
    M.compte(a).forEach(function (m) { if (memo.fait[a].indexOf(m.id) >= 0) p[m.piece] = 1; });
    return p;
  }
  function grade() { var g = M.GRADES[age], n = memo.fait[age].length, r = 0; g.forEach(function (x, i) { if (n >= x[0]) r = i; }); return { rang: r, nom: g[r][1] }; }
  function finie(a) { return memo.fait[a].length === M.compte(a).length; }
  function accueil() {
    toutArreter(); montrer('accueil');
    [4, 7].forEach(function (a) { var n = memo.fait[a].length, t = M.compte(a).length; $('#age' + a + ' .ou').textContent = n ? n + ' pièce' + (n > 1 ? 's' : '') + ' sur ' + t + (n === t ? ' : réparée' + NB + '!' : '') : ''; });
  }
  function choisirAge(a) { age = a; activites = M.ACTIVITES[a]; document.body.dataset.age = a === 9 ? 7 : a; document.body.dataset.serie = a; etabli(); parler(memo.fait[a].length ? 'Te revoilà' + NB + '! Touche la boîte pour l’écouter, ou choisis une activité.' : 'Bonjour' + NB + '! Je suis Picot, le hérisson horloger. Il manque des pièces à ma boîte à musique. Choisis une activité pour m’aider à les retrouver.'); }
  function icone(m) { var img = 'a' + maj(m.id); return D.I[img] ? img : m.id === 'fort' ? 'chatDort' : m.id === 'maison' ? 'maison' : 'aAtelier'; }
  var CHOISIR = 'Touche la boîte pour l’écouter, ou choisis une activité.';
  function etabli(retour) {
    toutArreter(); montrer('etabli');
    $('#plusFacile').hidden = age === 4; $('#plusDifficile').hidden = age === 9 || age === 7 && !(finie(7) || memo.fait[9].length || cran() >= 8.8);
    var n = memo.fait[age].length, t = M.compte(age).length, suiv = activites.filter(function (m) { return !m.libre && !estFait(m); })[0];
    $('#laBoite').innerHTML = D.boite(pieces(age)) + '<span class="lancer">' + LIRE + '</span>';
    $('#laBoite').classList.toggle('finie', finie(age)); $('#laBoite').classList.remove('marche');
    $('#grade').innerHTML = '<b>' + grade().nom + '</b><span>' + (n === t ? 'La boîte est réparée' + NB + '!' : n + ' pièce' + (n > 1 ? 's' : '') + ' sur ' + t) + '</span>';
    $('#airs').innerHTML = memo.boite[age] ? '<button type="button" class="btn petit clair" data-air="picot">' + im('cylindre') + '<span>La ritournelle</span></button><button type="button" class="btn petit clair" data-air="moi">' + im('aBulles') + '<span>Mon air</span></button>' : '';
    $('#liste').innerHTML = activites.map(function (m, i) {
      var e = memo.etoiles[age][m.id] || 0, img = icone(m), fait = estFait(m);
      return '<button type="button" class="mission' + (fait ? ' faite' : '') + (m === suiv ? ' suivante' : '') + (m.id === 'atelier' ? ' atelier' : '') + '" data-i="' + i + '" aria-label="' + attr(m.nom + (e ? ', ' + e + ' étoile' + (e > 1 ? 's' : '') : '')) + '">' +
        im(img) + '<b>' + m.nom + '</b>' + (age !== 4 ? '<span class="quoi">' + m.quoi + '</span>' : '') +
        (m.libre ? '<span class="quoi">Invente ce que tu veux</span>' : etoiles(e)) + (m.piece ? '<span class="gain">' + D.un(m.piece) + '</span>' : '') + (memo.or[age][m.id] ? '<span class="or">' + D.un('oreille') + '</span>' : '') + '</button>';
    }).join('');
    if (retour) { var b = $('.mission[data-i="' + retour.i + '"]'); if (b) { if (b.scrollIntoView) b.scrollIntoView({ block: 'nearest' }); if (retour.clavier) b.focus(); } if (age === 4) parler(CHOISIR); }
  }
  // la boîte joue : sa ritournelle, avec les notes déjà retrouvées, ou l'air que l'enfant y a mis
  function jouerBoite(elt, mien, fin) {
    var R = M.RITOURNELLE, n = memo.fait[age].length, t = M.compte(age).length, x = mien && memo.boite[age];
    function etat(oui) { elt.classList.toggle('marche', oui); }
    if (lecture && elt.classList.contains('marche')) { stop(); etat(false); return; }
    taire(); etat(true);
    function fini() { etat(false); if (fin) fin(); }
    if (x) { var a = toutAir(x); joue(a, { bpm: M.TEMPOS[x.tempo], timbre: x.timbre, basse: accomp(x.accomp, M.duree(a)), fin: fini }); return; }
    var q = 0, b = R.basse.map(function (y) { var z = { m: y.m, t: q, d: y.d }; q += y.d; return z; });
    joue(R.notes, { bpm: R.bpm, timbre: 'boite', basse: n * 2 >= t ? b : [], basseTimbre: 'boite', tic: function (i) { return !M.presente(i, n, t); }, fin: fini });
  }

  /* ───────── le déroulé d'une activité ───────── */
  var hasard = Math.random;
  function lancer(k) {
    toutArreter();
    hasard = GRAINE ? M.hasard(+GRAINE * 101 + k * 7 + age) : Math.random;
    jeu.k = k; jeu.m = activites[k]; jeu.manches = M.manches(age, jeu.m.id, hasard); jeu.i = 0; jeu.erreurs = 0; jeu.oreille = !!jeu.m.oreille;
    montrer('jeu'); $('#titre').textContent = jeu.m.nom;
    manche();
  }
  function points() { $('#pts').innerHTML = jeu.manches.length > 1 ? jeu.manches.map(function (_, i) { return '<i' + (i < jeu.i ? ' class="fait"' : i === jeu.i ? ' class="ici"' : '') + '></i>'; }).join('') : ''; }
  function manche() {
    var m = jeu.manches[jeu.i];
    jeu.bloque = false; jeu.vu = false; points();
    if (!cache()) jeu.oreille = false;
    corps.dataset.t = m.t; corps.dataset.vue = m.vue || ''; document.body.dataset.t = m.t;
    jeu.T = T[m.t](m);
    $('#ecouter').hidden = !jeu.T.ecoute;
    if (m.dit) consigne(m.dit, '', function () { if (jeu.T && jeu.T.ecoute && !jeu.T.commence) jeu.T.ecoute(true); });
    rendre();
  }
  function consigne(txt, humeur, apres) {
    $('#texte').innerHTML = txt; $('#tete').innerHTML = D.tete(humeur || '');
    if (!humeur) jeu.parle = txt;
    parler(txt, apres);
  }
  function rendre() {
    if (!jeu.T) return;
    var a = document.activeElement, k = a && corps.contains(a) && a.getAttribute('data-k');
    jeu.T.dessine(); corps.classList.toggle('cache', cache());
    if (k) { var e = $('[data-k="' + k + '"]', corps); if (e && !e.disabled) e.focus({ preventScroll: true }); }
  }
  // « à l'oreille seule » : on cache les hauteurs ; elles reviennent après une erreur, ou si le son est coupé
  function cache() { return !!(memo.aveugle && jeu.m && jeu.m.oreille && !jeu.vu && !memo.muet); }
  function yeux() { $('#yeux').innerHTML = D.un(memo.aveugle ? 'oreille' : 'oeil'); $('#yeux').setAttribute('aria-pressed', memo.aveugle ? 'true' : 'false'); $('#yeux').classList.toggle('actif', memo.aveugle); }
  function rate(elt, aide) {
    jeu.erreurs++; jeu.vu = true; jeu.oreille = false; stop(); effet('oups'); relance(elt, 'non');
    consigne(aide || 'Pas tout à fait. Écoute encore' + NB + '!', 'oups');
    corps.classList.remove('cache');
  }
  function gagne(apres, elt, air) {          // air : une musique à jouer avant de passer à la suite
    jeu.bloque = true; stop(); jeu.T.commence = true;
    var r = (elt || scene).getBoundingClientRect(); eclats(r.left + r.width / 2, r.top + r.height / 2, 16);
    function suite() { plusTard(function () { jeu.i++; if (jeu.i < jeu.manches.length) manche(); else feter(); }, 550); }
    function mots() { effet('oui'); $('#texte').innerHTML = apres; $('#tete').innerHTML = D.tete('joie'); plusTard(function () { parler(apres, function () { plusTard(suite, voix && !memo.muet ? 0 : apres.length * 22); }); }, 450); }
    if (air) air(mots); else mots();
  }
  function ecouter() { audio(); if (!jeu.T || !jeu.T.ecoute || jeu.bloque) return; if (lecture) { stop(); return; } taire(); jeu.T.ecoute(false); }

  /* ───────── le ruban : une bande de papier où chaque bulle est une note (plus haut : plus aigu ; plus long : plus longtemps) ───────── */
  // o : { min, max, total (temps), noms, ton (la maison), bout (bulles à toucher), trou (rang d'une note à trouver), cl, basse, k (échelle des bulles), num }
  function ruban(air, W, H, o) {
    o = o || {};
    var hauteurs = air.filter(function (n) { return n.m !== null; }).map(function (n) { return n.m; }), min = o.min !== undefined ? o.min : Math.min.apply(null, hauteurs), max = o.max !== undefined ? o.max : Math.max.apply(null, hauteurs);
    if (max - min < 9) { var c = (max + min) / 2; min = c - 4.5; max = c + 4.5; }
    W = Math.floor(W); H = Math.floor(H);
    var total = o.total || M.duree(air), gx = o.ton !== undefined ? 34 : 12, u = (W - gx - 12) / total, court = Math.min.apply(null, air.map(function (n) { return n.d; }));
    var d = Math.max(9, Math.min(u * Math.max(0.6, court) * 0.96, H * (o.bout ? 0.42 : 0.26), 76)); if (o.bout) d = Math.max(44, Math.min(d, 76)); if (o.k) d *= o.k;
    var marge = Math.min(H * 0.1, 14), t = 0, s = '';
    function y(m) { return Math.round(marge + d / 2 + (H - 2 * marge - d) * (max - m) / (max - min)); }
    if (o.ton !== undefined) s += '<span class="ligne-maison" style="top:' + y(o.ton) + 'px"></span><span class="ici-maison" style="top:' + y(o.ton) + 'px">' + D.un('maison') + '</span>';
    air.forEach(function (n, i) {
      var x = gx + t * u; t += n.d;
      if (n.m === null) return;
      var trou = o.trou === i, col = trou ? '' : ';--c:' + M.couleur(n.m), nom = o.noms && !trou ? '<b>' + M.nom(n.m).replace(' bémol', '♭').replace(' dièse', '♯') + '</b>' : trou ? '<b>?</b>' : '';
      var st = 'style="--y:' + (trou ? Math.round(H / 2) : y(n.m)) + 'px;--ym:' + Math.round(H / 2) + 'px;left:' + Math.round(x + Math.min(u * n.d, d * 1.04) / 2) + 'px;--d:' + d.toFixed(1) + 'px;--q:' + Math.max(0, Math.round(u * n.d - d * 1.04)) + 'px' + col + '"';
      s += o.bout ? '<button type="button" class="b' + (o.cls && o.cls[i] ? ' ' + o.cls[i] : '') + '" data-i="' + i + '" data-k="n' + i + '" ' + st + ' aria-label="Note ' + (i + 1) + '">' + nom + '</button>'
        : '<span class="b' + (trou ? ' trou' : '') + (o.cls && o.cls[i] ? ' ' + o.cls[i] : '') + '" data-i="' + i + '" ' + st + '>' + nom + '</span>';
    });
    if (o.basse) s += '<span class="ligne-basse"></span>';
    return '<div class="ruban' + (o.cl ? ' ' + o.cl : '') + '" style="width:' + W + 'px;height:' + H + 'px"' + (o.nom ? ' data-nom="' + o.nom + '"' : '') + '>' + s + '</div>';
  }
  // allume les bulles d'un ruban pendant la lecture
  function allume(sel) {
    return function (i, ms) {
      if (cache() && ['choix', 'ecoute', 'etages'].indexOf(jeu.manches[jeu.i].t) >= 0) return;
      var e = $(sel + ' .b[data-i="' + i + '"]'); if (!e) return;
      e.classList.add('on'); setTimeout(function () { e.classList.remove('on'); }, Math.max(140, ms * 0.9));
    };
  }
  function bornes(airs) { var t = []; airs.forEach(function (a) { a.forEach(function (n) { if (n.m !== null) t.push(n.m); }); }); return { min: Math.min.apply(null, t), max: Math.max.apply(null, t), total: Math.max.apply(null, airs.map(M.duree)) }; }

  /* ───────── les moteurs ───────── */
  var T = {};
  function optsHTML(M_, st) {
    return '<div class="opts n' + M_.options.length + '">' + M_.options.map(function (o, i) {
      return '<button type="button" class="opt' + (st.faux[i] ? ' faux' : '') + '" data-i="' + i + '" data-k="o' + i + '"' + (st.faux[i] ? ' disabled' : '') + ' aria-label="' + attr(o.dit || o.txt) + '">' + im(o.img) + '<span class="t">' + o.txt + '</span></button>';
    }).join('') + '</div>';
  }
  function autre(n, bon, faux) { for (var i = 0; i < n; i++) if (i !== bon && !(faux && faux[i])) return i; return -1; }
  function valider(txt, actif, img) { return '<div class="valide">' + (img ? im(img) : '') + '<button type="button" class="btn vert" id="valider" data-k="v"' + (actif ? '' : ' disabled') + '>' + OK + '<span>' + txt + '</span></button></div>'; }

  // un son, deux étages : en haut chez la souris, en bas chez l'ours (toucher l'étage, ou y glisser la bulle)
  T.etages = function (m) {
    var st = { faux: {} }, mot = { haut: 'aigu', bas: 'grave' };
    function ecoute() { joue(m.air, { bpm: m.bpm, timbre: m.timbre, sur: function (i, ms) { var b = $('.bulle-son'); if (b) { relance(b, 'sonne'); } } }); }
    function essai(z) { if (z.dataset.z === m.bon) { z.classList.add('bon'); gagne(m.apres, z); } else { st.faux[z.dataset.z] = 1; rate(z, m.aide); plusTard(rendre, 450); } }
    return {
      dessine: function () {
        bas.innerHTML = '';
        function z(q, img) { return '<button type="button" class="etage ' + q + (st.faux[q] ? ' faux' : '') + '" data-z="' + q + '" data-k="' + q + '"' + (st.faux[q] ? ' disabled' : '') + ' aria-label="' + (q === 'haut' ? 'Aigu, chez la souris' : 'Grave, chez l’ours') + '">' + im(img) + '<b>' + mot[q] + '</b></button>'; }
        scene.innerHTML = '<div class="etages">' + z('haut', 'souris') + '<div class="palier"><button type="button" class="bulle-son ' + m.bon + '" data-k="son" aria-label="Réécouter le son"><span class="onde">' +
          D.svg('<path d="' + vague(m.bon === 'haut' ? 9 : 3) + '" fill="none"/>', '0 0 100 40') + '</span></button></div>' + z('bas', 'ours') + '</div>';
      },
      ecoute: ecoute,
      clic: function (b) { if (b.classList.contains('bulle-son')) ecoute(); else if (b.dataset.z) essai(b); },
      glisse: { prise: '.bulle-son', cible: '.etage', pose: function (z) { if (!z.disabled) essai(z); } },
      indice: function () { var f = m.bon === 'haut' ? 'bas' : 'haut'; return { bon: ['.etage.' + m.bon], faux: st.faux[f] ? null : ['.etage.' + f] }; }
    };
  };
  function vague(n) { var s = 'M6 20', i, l = 88 / n / 2; for (i = 0; i < n * 2; i++) s += 'q' + (l / 2).toFixed(2) + ' ' + (i % 2 ? 26 : -26) + ' ' + l.toFixed(2) + ' 0'; return s; }

  // une musique, plusieurs réponses en images
  T.choix = function (m) {
    var st = { faux: {} };
    function sur(sel) { var a = allume(sel); return function (i, ms) { a(i, ms); if (cache()) return; if (m.vue === 'danse') { var d = $('.danseuse'); if (d) { d.style.setProperty('--v', Math.round(ms) + 'ms'); d.classList.toggle('tourne'); relance(d.firstChild, 'saut'); } } if (m.vue === 'chat') relance($('.ondes'), 'sonne'); }; }
    function ecoute(debut) {
      if (m.vue === 'deux') { var a = M.regler(m.air, m.un), b = M.regler(m.air, m.deux); joue(a.air, { bpm: a.bpm, timbre: m.timbre, sur: allume('[data-nom="un"]'), fin: function () { plusTard(function () { joue(b.air, { bpm: b.bpm, timbre: m.timbre, sur: allume('[data-nom="deux"]') }); }, 500); } }); return; }
      joue(m.air, { bpm: m.bpm, timbre: m.timbre, vol: m.vol, basse: m.basse, basseTimbre: m.timbre, sur: sur('#scene') });
    }
    return {
      dessine: function () {
        bas.innerHTML = optsHTML(m, st);
        var b = place(), W = b.W, H = b.H, w = Math.min(W, 760);
        if (m.vue === 'chat') scene.innerHTML = '<div class="chat"><div class="boite">' + D.boite({ roue: 1, ressort: 1, cylindre: 1, peigne: 1, manivelle: 1, miroir: 1, danseuse: 1, clochettes: 1 }) + '<span class="ondes ' + (m.bon ? 'doux' : 'fort') + '"><i></i><i></i><i></i></span></div>' + im(st.fin && !m.bon ? 'chatReveil' : 'chatDort') + '</div>';
        else if (m.vue === 'danse') scene.innerHTML = '<div class="piste"><div class="danseuse"><span class="im">' + D.un('danseuse') + '</span></div>' + ruban(m.air, w, Math.max(64, Math.min(H * 0.36, 170)), {}) + '</div>';
        else if (m.vue === 'deux') { var x = M.regler(m.air, m.un), y = M.regler(m.air, m.deux), k = bornes([x.air, y.air]), h = Math.min((H - 10) / 2, 210), l = m.un.vite === m.deux.vite ? [1, 1] : [Math.max(0.5, Math.min(1, y.bpm / x.bpm)), Math.max(0.5, Math.min(1, x.bpm / y.bpm))];
          scene.innerHTML = '<div class="deux"><div><b class="rang">1</b>' + ruban(x.air, (w - 40) * l[0], h, { min: k.min, max: k.max, nom: 'un' }) + '</div><div><b class="rang">2</b>' + ruban(y.air, (w - 40) * l[1], h, { min: k.min, max: k.max, nom: 'deux' }) + '</div></div>'; }
        else scene.innerHTML = ruban(m.air, w, Math.min(H, 330), { noms: age !== 4, ton: m.ton });
      },
      ecoute: ecoute,
      clic: function (b) {
        var i = +b.dataset.i; if (!b.classList.contains('opt')) return;
        if (i === m.bon) { st.fin = true; rendre(); var z = $('.opt[data-i="' + i + '"]'); z.classList.add('bon'); gagne(m.apres, z); return; }
        st.faux[i] = 1; rate(b, m.aide); plusTard(rendre, 450);
      },
      indice: function () { var f = autre(m.options.length, m.bon, st.faux); return { bon: ['.opt[data-i="' + m.bon + '"]'], faux: f < 0 ? null : ['.opt[data-i="' + f + '"]'] }; }
    };
  };

  // plusieurs musiques : on touche pour écouter, puis on valide celle que l'on a choisie
  T.ecoute = function (m) {
    var st = { sel: -1, faux: {} }, n = m.options.length;
    function dureeBasse(o) { return o.basse ? accomp(o.basse, M.duree(o.air)) : []; }
    function jouer(i, fin) {
      var o = m.options[i], c = $('.carte-son[data-i="' + i + '"]');
      joue(o.air, { bpm: o.bpm || m.bpm, timbre: m.timbre, vol: o.vol, basse: dureeBasse(o), sur: allume('.carte-son[data-i="' + i + '"]'), fin: function () { var z = $('.carte-son[data-i="' + i + '"]'); if (z) z.classList.remove('joue-la'); if (fin) fin(); } });
      if (c) c.classList.add('joue-la');
    }
    function suite(k) { if (k < n) jouer(k, function () { plusTard(function () { if (st.sel < 0) suite(k + 1); }, 420); }); else if (m.mystere) mystere(); }
    function mystere() { joue(m.mystere.air, { bpm: m.bpm, timbre: m.timbre, sur: function () { relance($('.mystere'), 'sonne'); } }); }
    function ecoute(debut) {
      if (m.question) joue(m.question, { bpm: m.bpm, timbre: m.timbre, sur: allume('[data-nom="question"]') });
      else if (m.mystere && !debut) mystere(); else suite(0);
    }
    function carte(o, i, W, H, k) {
      var d, dedans;
      if (m.vue === 'son') { d = Math.min(W, H) * (cache() ? 0.5 : o.air[0].m === k.max ? 0.36 : 0.74); dedans = '<span class="grosse" style="width:' + Math.round(Math.min(W, H) * 0.76) + 'px"><span class="b" data-i="0" style="position:static;--d:' + Math.round(d) + 'px;--c:' + (cache() ? '#b9a7b8' : M.couleur(o.air[0].m)) + '"></span></span>'; }
      else dedans = (o.img ? im(o.img) : '') + ruban(o.air, m.vue === 'temps' ? W * Math.max(0.5, Math.min(1, 84 / o.bpm)) : W, H - (o.img ? 44 : 0), { min: k.min, max: k.max, k: m.vue === 'force' && !cache() ? (o.vol < 0.5 ? 0.5 : 1) : 1, ton: m.ton, basse: o.basse && !cache(), noms: age !== 4 && m.vue === 'ruban' && W / k.total > 30 });
      return '<button type="button"' + (m.vue === 'son' ? '' : ' style="width:' + Math.floor(W + 58) + 'px"') + ' class="carte-son' + (st.sel === i ? ' choisie' : '') + (st.faux[i] ? ' faux' : '') + '" data-i="' + i + '" data-k="c' + i + '"' + (st.faux[i] ? ' disabled' : '') + ' aria-pressed="' + (st.sel === i) + '" aria-label="' + attr('Écouter ' + (o.nom || 'la musique ' + (i + 1))) + '"><b class="rang">' + (i + 1) + '</b>' + dedans + '</button>';
    }
    return {
      dessine: function () {
        bas.innerHTML = valider(age === 4 ? 'Celle-là' + NB + '!' : 'C’est celle-là', st.sel >= 0, m.guide);
        var b = place(), k = bornes(m.options.map(function (o) { return o.air; }).concat(m.question ? [m.question] : [])), rangs = b.W > b.H * 1.25 && m.vue === 'son' || m.vue === 'son' && n === 2 ? 1 : n, cols = rangs === 1 ? n : 1;
        var hq = m.question ? Math.min(b.H / (n + 1) - 6, 170) : m.mystere ? 56 : 0, w = Math.min((b.W - (cols - 1) * 12) / cols, 780), h = Math.min((b.H - (hq ? hq + 8 : 0) - (rangs - 1) * 8) / rangs, m.vue === 'son' ? 320 : 200);
        scene.innerHTML = '<div class="cartes-son' + (cols > 1 ? ' cote' : '') + '">' + (m.question ? ruban(m.question, w, hq, { min: k.min, max: k.max, total: k.total, ton: m.ton, nom: 'question', cl: 'question', noms: (w - 46) / k.total > 30 }) : '') +
          m.options.map(function (o, i) { return carte(o, i, w - 58, h - 16, k); }).join('') + (m.mystere ? '<button type="button" class="btn or mystere" data-k="m">' + LIRE + '<span>L’air mystère</span></button>' : '') + '</div>';
      },
      ecoute: ecoute,
      clic: function (b) {
        if (b.classList.contains('mystere')) { mystere(); return; }
        if (b.classList.contains('carte-son')) { st.sel = +b.dataset.i; rendre(); taire(); jouer(st.sel); return; }
        if (b.id !== 'valider' || st.sel < 0) return;
        var i = st.sel, c = $('.carte-son[data-i="' + i + '"]');
        if (i === m.bon) { c.classList.add('bon'); gagne(m.apres, c); return; }
        st.faux[i] = 1; st.sel = -1; rate(c, m.aides ? m.aides[m.sortes[i]] : m.aide); plusTard(rendre, 450);
      },
      indice: function () { var f = autre(n, m.bon, st.faux); return { bon: ['.carte-son[data-i="' + m.bon + '"]', '#valider'], faux: f < 0 ? null : ['.carte-son[data-i="' + f + '"]', '#valider'] }; }
    };
  };

  // tourner la manivelle : chaque huitième de tour fait sonner une note ; la jauge montre l'allure
  T.manivelle = function (m) {
    var st = { a: 0, n: 0, dernier: 0, v: 0, prise: null, bons: 0 }, air = M.RITOURNELLE.notes, moi;
    function zone(v) { return !v ? 0.5 : Math.max(0.04, Math.min(0.96, (Math.log(1500) - Math.log(v)) / (Math.log(1500) - Math.log(110)))); }
    function maintenant() { return window.performance ? performance.now() : Date.now(); }
    function cran() {
      var t = maintenant(), dt = t - st.dernier; moi.commence = true; taire();
      if (dt < 70) return;
      st.v = st.dernier && dt < 1800 ? (st.v ? st.v * 0.55 + dt * 0.45 : dt) : 0; st.dernier = t;
      var bon = st.v && (m.but === 'lent' ? st.v > 400 : st.v < 330);
      une('boite', air[st.n % air.length].m, 0.4); st.n++; if (bon) st.bons++;
      maj_(bon);
      if (st.bons >= m.n) gagne(m.apres, $('.meule'));
    }
    function maj_(bon) {
      var j = $('.jauge .aig'); if (!j) return; j.style.left = zone(st.v) * 100 + '%'; $('.jauge').classList.toggle('juste', !!bon);
      $('.meule .bras').style.transform = 'rotate(' + st.a + 'deg)'; $$('.compte i').forEach(function (e, i) { e.classList.toggle('fait', i < st.bons); });
      var d = $('.meule .danse'); if (d) d.classList.toggle('tourne');
    }
    function angle(e) { var r = $('.meule .roue-m').getBoundingClientRect(); return Math.atan2(e.clientY - r.top - r.height / 2, e.clientX - r.left - r.width / 2) * 180 / Math.PI; }
    return (moi = {
      dessine: function () {
        bas.innerHTML = '<div class="jauge-boite"><div class="jauge ' + m.but + '">' + im('tortue') + '<span class="rail"><span class="cible-j"></span><span class="aig"></span></span>' + im('lievre') + '</div><div class="compte" aria-hidden="true">' + new Array(m.n + 1).join('<i></i>') + '</div></div>';
        var b = place(), c = Math.floor(Math.min(b.W, b.H, 380));
        scene.innerHTML = '<div class="meule" style="width:' + c + 'px;height:' + c + 'px"><button type="button" class="roue-m" data-k="r" aria-label="Tourner la manivelle : une pression, un cran"><span class="disque">' + D.un('roue') + '</span><span class="bras" style="transform:rotate(' + st.a + 'deg)"><i></i></span></button></div>';
        maj_(false);
      },
      clic: function (b) { if (b.classList.contains('roue-m') && !st.glisse) { st.a += 45; cran(); } st.glisse = false; },
      bas: function (e) { if (!e.target.closest('.roue-m')) return; st.prise = { a: angle(e), cumul: 0, id: e.pointerId }; st.glisse = false; },
      bouge: function (e) {
        if (!st.prise || st.prise.id !== e.pointerId || jeu.bloque) return;
        var a = angle(e), d = a - st.prise.a; if (d > 180) d -= 360; if (d < -180) d += 360;
        st.prise.a = a; st.prise.cumul += d; st.a += d; if (Math.abs(st.prise.cumul) > 6) st.glisse = true;
        $('.meule .bras').style.transform = 'rotate(' + st.a + 'deg)';
        while (Math.abs(st.prise && st.prise.cumul) >= 45) { st.prise.cumul -= 45 * Math.sign(st.prise.cumul); cran(); }
      },
      haut: function () { st.prise = null; },
      indice: function () { return { bon: ['.roue-m'], faux: null, rythme: m.but === 'lent' ? 520 : 150, fois: m.n + 3 }; }
    });
  };

  // jouer sur les lames du peigne : rejouer un modèle, ou faire monter la mélodie
  T.peigne = function (m) {
    var st = { pos: 0, rate: 0 }, clair = m.vue === 'escalier', k = bornes([m.lames.map(function (x) { return { m: x, d: 1 }; })]);
    function ecoute() { var n = m.air.length - 1, a = allume('#scene'); joue(m.modele || m.air, { bpm: m.bpm, timbre: m.timbre, sur: m.envers ? function (i, ms) { a(n - i, ms); } : a }); }      // à l'envers : le papier défile de la fin au début
    var moi = {
      dessine: function () {
        var n = m.lames.length;
        bas.innerHTML = '<div class="peigne n' + n + '">' + m.lames.map(function (x, i) {
          var l = 1 - 0.55 * (x - k.min) / (k.max - k.min || 1);
          return '<button type="button" class="lame' + (st.rate > 1 && m.air[st.pos] && m.air[st.pos].m === x ? ' aide' : '') + '" data-m="' + x + '" data-k="l' + i + '" aria-label="Lame ' + (age !== 4 ? M.nom(x) + (x >= 84 ? ' aigu' : '') : i + 1) + '" style="--l:' + l.toFixed(3) + ';--c:' + M.couleur(x) + '"><span>' + (age !== 4 ? M.nom(x) : '') + '</span></button>';
        }).join('') + '</div>';
        var b = place(), cls = m.air.map(function (_, i) { return i < st.pos ? 'trouve' : i === st.pos ? 'attend' : 'avenir'; });
        scene.innerHTML = ruban(m.air, Math.min(b.W, 760), Math.min(b.H, 320), { min: k.min, max: k.max, noms: false, cls: cls, cl: 'modele' + (clair ? ' escalier' : '') });
      },
      ecoute: clair ? null : ecoute,
      clic: function (b) {
        if (!b.dataset.m) return;
        var x = +b.dataset.m; stop(); taire(); moi.commence = true; une(m.timbre, x, 0.5); relance(b, 'sonne');
        if (x !== m.air[st.pos].m) { st.rate++; plusTard(function () { rate(b, clair ? (st.pos ? m.aide2 : m.aide) : m.aide); plusTard(rendre, 400); }, 260); return; }
        st.pos++; st.rate = 0; rendre(); relance($('.lame[data-m="' + x + '"]'), 'sonne');
        if (st.pos >= m.air.length) { jeu.bloque = true; plusTard(function () { gagne(m.apres, scene, function (fin) { joue(m.air, { bpm: m.bpm * 1.25, timbre: m.timbre, sur: allume('#scene'), fin: fin }); }); }, 450); }
      },
      touche: function (e) { var n = +e.key; if (n >= 1 && n <= m.lames.length) { var b = $$('.lame')[n - 1]; b.click(); return true; } },
      indice: function () { var x = m.air[st.pos].m, f = m.lames.filter(function (y) { return y !== x; })[0]; return { bon: ['.lame[data-m="' + x + '"]'], faux: ['.lame[data-m="' + f + '"]'] }; }
    };
    return moi;
  };

  // des tiroirs qui chantent : trouver les paires
  T.paires = function (m) {
    var n = m.tiroirs.length, st = { ouverts: [], finis: {}, vus: {}, ferme: 0 };
    function jouer(i) { var s = m.sons[m.tiroirs[i]]; joue(s.air, { bpm: 100, timbre: s.timbre, sur: allume('.tiroir[data-i="' + i + '"]') }); }
    var moi = {
      dessine: function () {
        bas.innerHTML = '';
        var b = place(), cols = n === 4 ? (b.W > b.H * 1.9 ? 4 : 2) : (b.W > b.H ? 3 : 2), l = n / cols, w = Math.min((b.W - 24 - (cols - 1) * 10) / cols, 250), h = Math.min((b.H - 24 - (l - 1) * 10) / l, w * 0.8, 200);
        scene.innerHTML = '<div class="commode" style="grid-template-columns:repeat(' + cols + ',' + Math.floor(w) + 'px)">' + m.tiroirs.map(function (s, i) {
          var o = st.ouverts.indexOf(i) >= 0, f = st.finis[i], x = m.sons[s];
          return '<button type="button" class="tiroir' + (o || f ? ' ouvert' : '') + (f ? ' fini' : '') + '" data-i="' + i + '" data-k="t' + i + '" style="height:' + Math.floor(h) + 'px" aria-label="Tiroir ' + (i + 1) + (f ? ', trouvé' : '') + '">' +
            (o || f ? (cache() && !f ? '<span class="im note">' + D.un('oreille') + '</span>' : ruban(x.air, w - 28, h - 30, { min: 55, max: 86 })) : '<i class="bouton-t"></i>') + '</button>';
        }).join('') + '</div>';
      },
      clic: function (b) {
        if (!b.classList.contains('tiroir')) return;
        var i = +b.dataset.i, a; taire(); moi.commence = true;
        if (st.finis[i] || (st.ouverts.length === 1 && st.ouverts[0] === i)) { jouer(i); return; }
        if (st.ouverts.length > 1) { st.ouverts = []; }
        st.ouverts.push(i); effet('tiroir'); rendre(); jouer(i);
        if (st.ouverts.length < 2) { st.vus[i] = 1; return; }
        a = st.ouverts[0];
        if (m.tiroirs[a] === m.tiroirs[i]) {
          st.finis[a] = st.finis[i] = 1; st.ouverts = [];
          plusTard(function () { effet('plop'); rendre(); $$('.tiroir[data-i="' + a + '"],.tiroir[data-i="' + i + '"]').forEach(function (z) { relance(z, 'joli'); }); }, 900);
          if (Object.keys(st.finis).length === n) { jeu.bloque = true; plusTard(function () { gagne(m.apres, scene); }, 1200); }
          return;
        }
        // une paire ratée ne compte comme erreur que si les deux tiroirs avaient déjà été entendus
        var connu = st.vus[a] === 2 && st.vus[i], jeton = ++st.ferme; if (connu) { jeu.erreurs++; jeu.oreille = false; } st.vus[a] = 2; st.vus[i] = 2;
        plusTard(function () { if (st.ferme === jeton && st.ouverts.length === 2) { st.ouverts = []; rendre(); $('#texte').innerHTML = m.aide; $('#tete').innerHTML = D.tete('ecoute'); if (connu) parler(m.aide); } }, 2200);
      },
      indice: function () {
        var i, j, a = st.ouverts.length === 1 ? st.ouverts[0] : -1, f = -1;
        for (i = 0; i < n && a < 0; i++) if (!st.finis[i]) a = i;
        for (j = 0, i = -1; j < n; j++) { if (j !== a && !st.finis[j]) { if (m.tiroirs[j] === m.tiroirs[a]) i = j; else f = j; } }
        var s = function (x) { return '.tiroir[data-i="' + x + '"]'; };
        return { bon: st.ouverts.length === 1 ? [s(i)] : [s(a), s(i)], faux: f < 0 || st.ouverts.length === 1 ? null : [s(a), s(f)], doux: true };
      }
    };
    return moi;
  };

  // poser des bulles de couleur sur le ruban : la première mélodie, ou une réponse à une question
  T.bulles = function (m) {
    var st = { p: m.modele ? [m.modele[0].m] : [] }, moi, g = { min: m.notes[0], max: m.notes[m.notes.length - 1] };
    function plein() { return st.p.length === m.n; }
    function air() { return st.p.map(function (x, i) { return { m: x, d: i === m.n - 1 ? 2 : 1 }; }); }
    function ecoute(debut) {
      if (m.modele) { joue(m.modele, { bpm: m.bpm, timbre: m.timbre, sur: allume('[data-nom="moi"]') }); return; }
      if (debut && !m.question) return;
      var a = air();
      if (m.question && (debut || !a.length)) { joue(m.question, { bpm: m.bpm, timbre: m.timbre, sur: allume('[data-nom="question"]') }); return; }
      if (m.question) { var q = m.question, l = allume('[data-nom="question"]'), h = allume('[data-nom="moi"]'); joue(M.colle(q, a), { bpm: m.bpm, timbre: m.timbre, sur: function (i, ms) { if (i < q.length) l(i, ms); else h(i - q.length, ms); } }); return; }
      if (a.length) joue(a, { bpm: m.bpm, timbre: m.timbre, sur: allume('[data-nom="moi"]') });
    }
    function dessin(W, H) {
      var gx = m.ton ? 34 : 8, u = (W - gx - 8) / m.n, d = Math.max(44, Math.min(u * 0.94, 78, H * 0.4)), s = '', i;
      if (d > u) d = u;
      function y(x) { return Math.round(12 + d / 2 + (H - 24 - d) * (g.max - x) / (g.max - g.min)); }
      if (m.ton) s += '<span class="ligne-maison" style="top:' + y(m.ton) + 'px"></span><span class="ici-maison" style="top:' + y(m.ton) + 'px">' + D.un('maison') + '</span>';
      for (i = 0; i < m.n; i++) s += i < st.p.length ? '<button type="button" class="b pose" data-p="' + i + '" data-i="' + i + '" data-k="p' + i + '" style="--y:' + y(st.p[i]) + 'px;left:' + Math.round(gx + u * (i + 0.5)) + 'px;--d:' + Math.round(d) + 'px;--q:0px;--c:' + M.couleur(st.p[i]) + '" aria-label="Enlever la bulle ' + (i + 1) + '">' + (age !== 4 ? '<b>' + M.nom(st.p[i]) + '</b>' : '') + '</button>'
        : '<span class="b creuse' + (i === st.p.length ? ' ici' : '') + '"' + (m.modele ? ' data-i="' + i + '"' : '') + ' style="--c:#cbb9c6;--y:' + Math.round(H / 2) + 'px;left:' + Math.round(gx + u * (i + 0.5)) + 'px;--d:' + Math.round(d * 0.8) + 'px;--q:0px"></span>';
      return '<div class="ruban moi" data-nom="moi" style="width:' + Math.floor(W) + 'px;height:' + Math.floor(H) + 'px">' + s + '</div>';
    }
    return (moi = {
      dessine: function () {
        bas.innerHTML = '<div class="plateau"><div class="bulles n' + m.notes.length + '">' + m.notes.map(function (x, i) { return '<button type="button" class="bul" data-n="' + x + '" data-k="n' + i + '" style="--c:' + M.couleur(x) + '"' + (plein() ? ' disabled' : '') + ' aria-label="Bulle ' + (age !== 4 ? M.nom(x) : i + 1) + '">' + (age !== 4 ? M.nom(x) : '') + '</button>'; }).join('') + '</div>' +
          '<button type="button" class="btn vert" id="valider" data-k="v"' + (plein() ? '' : ' disabled') + '>' + (m.modele ? OK : LIRE) + '<span>' + (m.modele ? 'C’est écrit' + NB + '!' : m.danse ? 'Danse' + NB + '!' : 'Joue' + NB + '!') + '</span></button></div>';
        var b = place(), w = Math.min(b.W, 800), hq = m.question ? Math.min(b.H * 0.4, 170) : 0, hd = m.danse && b.H > 260 ? Math.min(b.H * 0.34, 170) : 0;
        scene.innerHTML = '<div class="cartes-son">' + (hq ? ruban(m.question, w, hq, { nom: 'question', cl: 'question', ton: m.ton, noms: (w - 46) / 8 > 34 }) : '') + (hd ? '<div class="danseuse" style="height:' + hd + 'px"><span class="im">' + D.un('danseuse') + '</span></div>' : '') + dessin(w, Math.min(b.H - (hq || hd ? (hq || hd) + 8 : 0), 330)) + '</div>';
      },
      ecoute: m.question || m.modele ? ecoute : null,
      clic: function (b) {
        moi.commence = true; taire();
        if (b.dataset.n && !plein()) { stop(); st.p.push(+b.dataset.n); une(m.timbre, +b.dataset.n, 0.45); rendre(); relance($('.b.pose[data-p="' + (st.p.length - 1) + '"]'), 'arrive'); return; }
        if (b.dataset.p) { if (m.modele && b.dataset.p === '0') { une(m.timbre, st.p[0], 0.45); return; } stop(); effet('plop'); st.p.splice(+b.dataset.p, 1); rendre(); return; }
        if (b.id !== 'valider' || !plein()) return;
        if (m.regle === 'maison' && st.p[m.n - 1] % 12 !== m.ton % 12) { rate($('.b.pose[data-p="' + (m.n - 1) + '"]'), m.aide); return; }
        if (m.modele) {                        // la dictée : on garde le début juste, et on reprend à la première note qui diffère
          var j = 0; while (j < m.n && st.p[j] === m.modele[j].m) j++;
          if (j < m.n) { rate($('.b.pose[data-p="' + j + '"]'), (j === 1 ? '' : 'Les ' + j + ' premières notes sont justes. ') + m.aide); plusTard(function () { st.p.length = j; rendre(); }, 700); return; }
        }
        jeu.bloque = true; $('#valider').disabled = true;
        if (m.garder && !memo.boite[4]) memo.boite[4] = M.airPropre({ parts: [st.p.map(function (y) { return m.notes.indexOf(y); })], accomp: 'pompe' }, 4);   // sa grande mélodie va dans la boîte
        gagne(m.apres, scene, function (fin) {
          var a = air(), q = m.question, l = allume('[data-nom="question"]'), h = allume('[data-nom="moi"]'), k = q ? q.length : 0;
          joue(q ? M.colle(q, a) : m.modele ? a : M.colle(a, a), { bpm: m.bpm, timbre: m.timbre, basse: q || m.modele ? [] : accomp(m.danse ? 'pompe' : 'bourdon', 2 * M.duree(a)), sur: function (i, ms) { if (i < k) l(i, ms); else h((i - k) % a.length, ms); var d = $('.danseuse'); if (d) { d.style.setProperty('--v', Math.round(ms) + 'ms'); d.classList.toggle('tourne'); relance(d.firstChild, 'saut'); } }, fin: fin });
        });
      },
      indice: function () {
        if (m.modele) { var w = m.modele[Math.min(st.p.length, m.n - 1)].m, f = m.notes.filter(function (y) { return y !== w; })[0]; if (plein()) return { bon: ['#valider'], faux: null }; return st.p.length === m.n - 1 ? { bon: ['.bul[data-n="' + w + '"]'], faux: ['.bul[data-n="' + f + '"]', '#valider'] } : { bon: ['.bul[data-n="' + w + '"]'], faux: null }; }
        if (plein()) return m.regle && st.p[m.n - 1] % 12 !== 0 ? { bon: ['.b.pose[data-p="' + (m.n - 1) + '"]'], faux: null } : { bon: ['#valider'], faux: null }; var i = st.p.length, x = m.regle && i === m.n - 1 ? (st.essai ? 0 : (st.essai = 1, 2)) : (i * 2) % m.notes.length; return { bon: ['.bul[data-n="' + m.notes[x] + '"]'], faux: null }; }
    });
  };

  // deux mélodies, une note a bougé
  T.intrus = function (m) {
    var st = { faux: {}, fin: false }, k = bornes([m.air, m.copie]);
    function ecoute() {
      joue(m.air, { bpm: m.bpm, timbre: m.timbre, sur: allume('[data-nom="un"]'), fin: function () { plusTard(function () { joue(m.copie, { bpm: m.bpm, timbre: m.timbre, sur: allume('[data-nom="deux"]') }); }, 550); } });
    }
    return {
      dessine: function () {
        bas.innerHTML = '';
        var b = place(), w = Math.min(b.W - 34, 760), h = Math.min((b.H - 12) / 2, 220), o = { min: k.min, max: k.max };
        scene.innerHTML = '<div class="deux"><div><b class="rang">1</b>' + ruban(m.air, w, h, { min: o.min, max: o.max, nom: 'un', noms: true, cls: st.fin ? m.air.map(function (_, i) { return i === m.bon ? 'montre' : ''; }) : null }) + '</div>' +
          '<div><b class="rang">2</b>' + ruban(m.copie, w, h, { min: o.min, max: o.max, nom: 'deux', bout: true, noms: st.fin, cl: st.fin ? '' : 'secret', cls: m.air.map(function (_, i) { return st.faux[i] ? 'faux' : st.fin && i === m.bon ? 'montre' : ''; }) }) + '</div></div>';
      },
      ecoute: ecoute,
      clic: function (b) {
        if (!b.classList.contains('b')) return;
        var i = +b.dataset.i;
        if (i === m.bon) { st.fin = true; rendre(); gagne(m.apres, $('[data-nom="deux"] .b[data-i="' + i + '"]')); return; }
        if (st.faux[i]) return; st.faux[i] = 1; rate(b, m.aide); plusTard(rendre, 450);
      },
      indice: function () { var f = autre(m.air.length, m.bon, st.faux); return { bon: ['[data-nom="deux"] .b[data-i="' + m.bon + '"]'], faux: f < 0 ? null : ['[data-nom="deux"] .b[data-i="' + f + '"]'] }; }
    };
  };

  // la dernière note manque : laquelle ramène à la maison ?
  T.fin = function (m) {
    var st = { faux: {}, essai: null }, n = m.air.length - 1;
    function air(x) { return m.air.slice(0, x === null ? n : n + 1).map(function (y, i) { return { m: i === n ? x : y.m, d: y.d }; }); }
    var moi = {
      dessine: function () {
        bas.innerHTML = '<div class="plateau"><div class="bulles n3">' + m.options.map(function (x, i) { return '<button type="button" class="bul gr' + (st.faux[i] ? ' faux' : '') + '" data-i="' + i + '" data-k="o' + i + '" style="--c:' + M.couleur(x) + '"' + (st.faux[i] ? ' disabled' : '') + ' aria-label="' + attr('Finir par ' + M.nom(x)) + '">' + M.nom(x).replace(' bémol', '♭') + '</button>'; }).join('') + '</div></div>';
        var b = place(), k = bornes([m.air, m.options.map(function (x) { return { m: x, d: 1 }; })]), a = m.air.map(function (y, i) { return { m: i === n && st.essai !== null ? st.essai : y.m, d: y.d }; });
        scene.innerHTML = ruban(a, Math.min(b.W, 780), Math.min(b.H, 330), { ton: m.ton, min: k.min, max: k.max, trou: st.essai === null ? n : -1, noms: (Math.min(b.W, 780) - 46) / M.duree(m.air) > 28 });
      },
      ecoute: function () { joue(air(null), { bpm: m.bpm, timbre: m.timbre, sur: allume('#scene') }); },
      clic: function (b) {
        if (!b.classList.contains('bul')) return;
        var i = +b.dataset.i, x = m.options[i], court = m.air.slice(Math.max(0, n - 3), n).concat({ m: x, d: 2 });
        moi.commence = true; taire(); st.essai = x; rendre(); jeu.bloque = true;
        joue(court, { bpm: m.bpm, timbre: m.timbre, sur: function (j, ms) { allume('#scene')(j + Math.max(0, n - 3), ms); }, fin: function () {
          jeu.bloque = false;
          if (i === m.bon) { gagne(m.apres, $('.ici-maison'), function (fin) { joue(air(x), { bpm: m.bpm * 1.3, timbre: m.timbre, basse: m.accord || [], basseTimbre: m.timbre, sur: allume('#scene'), fin: fin }); }); return; }
          st.faux[i] = 1; rate($('.bul[data-i="' + i + '"]'), m.aide); plusTard(function () { st.essai = null; rendre(); }, 700);
        } });
      },
      indice: function () { var f = autre(m.options.length, m.bon, st.faux); return { bon: ['.bul[data-i="' + m.bon + '"]'], faux: f < 0 ? null : ['.bul[data-i="' + f + '"]'] }; }
    };
    return moi;
  };

  // trois leviers : la vitesse, la couleur (majeur ou mineur), la hauteur
  T.leviers = function (m) {
    var st = { r: m.but ? { vite: !m.but.vite, clair: !m.but.clair, haut: m.but.haut } : { vite: true, clair: true, haut: true }, hum: -1 }, moi;
    var L = [['vite', 'lievre', 'tortue', 'vite', 'lent'], ['clair', 'soleil', 'lune', 'majeur', 'mineur'], ['haut', 'souris', 'ours', 'aigu', 'grave']];
    function ecoute() { var a = M.regler(m.air, st.r); joue(a.air, { bpm: a.bpm, timbre: m.timbre, sur: allume('#scene') }); }
    return (moi = {
      dessine: function () {
        bas.innerHTML = '<div class="plateau">' + (m.but ? '<div class="modele-l"><b>Modèle</b>' + L.map(function (l) { return im(m.but[l[0]] ? l[1] : l[2]); }).join('') + '</div>' : '<div class="humeurs">' + M.HUMEURS.map(function (h, i) { return '<button type="button" class="opt hum' + (st.hum === i ? ' choisie' : '') + '" data-h="' + i + '" data-k="h' + i + '" aria-pressed="' + (st.hum === i) + '">' + im(h.id) + '<span class="t">' + h.nom + '</span></button>'; }).join('') + '</div>') +
          '<button type="button" class="btn vert" id="valider" data-k="v"' + (m.but || st.hum >= 0 ? '' : ' disabled') + '>' + OK + '<span>' + (m.but ? 'Comme le modèle' : 'C’est mon humeur') + '</span></button></div>';
        var b = place(), a = M.regler(m.air, st.r), k = bornes([m.air, M.transpose(m.air, -12)]), hl = Math.min(120, b.H * 0.46), w = Math.min(b.W, 760);
        scene.innerHTML = '<div class="cartes-son">' + (b.H - hl > 70 ? ruban(a.air, w * (st.r.vite ? 0.62 : 1), Math.min(b.H - hl - 10, 230), { min: k.min - 2, max: k.max }) : '') + '<div class="leviers" style="height:' + Math.floor(hl) + 'px">' + L.map(function (l) {
          var v = st.r[l[0]];
          return '<button type="button" class="levier" data-l="' + l[0] + '" data-k="' + l[0] + '" aria-label="' + attr('Levier : ' + (v ? l[3] : l[4]) + '. Toucher pour changer') + '"><span class="im' + (v ? ' actif' : '') + '">' + D.un(l[1]) + '</span><span class="tige ' + (v ? 'g' : 'd') + '"><i></i></span><span class="im' + (v ? '' : ' actif') + '">' + D.un(l[2]) + '</span><b>' + (v ? l[3] : l[4]) + '</b></button>';
        }).join('') + '</div></div>';
      },
      ecoute: ecoute,
      clic: function (b) {
        moi.commence = true;
        if (b.dataset.l) { taire(); effet('clic'); st.r[b.dataset.l] = !st.r[b.dataset.l]; rendre(); ecoute(); return; }
        if (b.dataset.h) { taire(); stop(); effet('clic'); st.hum = +b.dataset.h; rendre(); return; }
        if (b.id !== 'valider') return;
        if (m.but) { var f = L.filter(function (l) { return st.r[l[0]] !== m.but[l[0]]; })[0]; if (f) { rate($('.levier[data-l="' + f[0] + '"]'), m.aide); return; } }
        gagne((m.but ? '' : 'Ton air ' + M.HUMEURS[st.hum].nom + NB + '! ') + m.apres, scene, function (fin) { var a = M.regler(m.air, st.r); joue(a.air, { bpm: a.bpm, timbre: m.timbre, basse: [], sur: allume('#scene'), fin: fin }); });
      },
      indice: function () {
        if (!m.but) return st.hum < 0 ? { bon: ['.hum[data-h="3"]', '.levier[data-l="vite"]'], faux: null } : { bon: ['#valider'], faux: null };
        return { bon: L.filter(function (l) { return st.r[l[0]] !== m.but[l[0]]; }).map(function (l) { return '.levier[data-l="' + l[0] + '"]'; }).concat('#valider'), faux: ['#valider'] };
      }
    });
  };

  // le plan d'une chanson : retrouver l'ordre des parties A et B, ou l'inventer
  function paletteAB(m, bloq) {
    var k = bornes([m.parties.A, m.parties.B]); return '<div class="palette">' + ['A', 'B'].map(function (x) { return '<div class="partie ' + x + '"><button type="button" class="poser" data-x="' + x + '" data-k="x' + x + '"' + (bloq ? ' disabled' : '') + ' aria-label="Poser la partie ' + x + '"><b>' + x + '</b><span>' + (m.noms ? m.noms['AB'.indexOf(x)] : x === 'A' ? 'couplet' : 'refrain') + '</span><i class="apercu">' + ruban(m.parties[x], 84, 34, { min: k.min, max: k.max, nom: 'ref' + x }) + '</i></button><button type="button" class="rond" data-e="' + x + '" data-k="e' + x + '" aria-label="Écouter la partie ' + x + '">' + LIRE + '</button></div>'; }).join('') + '</div>';
  }
  function cases(m, n, dedans) {
    var b = place(), cols = b.W > b.H * 1.5 ? n : n > 3 ? 2 : n, l = Math.ceil(n / cols), w = Math.min((b.W - (cols - 1) * 10) / cols, 300), h = Math.min((b.H - (l - 1) * 10) / l, 210);
    if (n === 5 && cols === 2) { l = 3; h = Math.min((b.H - 20) / 3, 210); }
    return '<div class="plan" style="grid-template-columns:repeat(' + cols + ',' + Math.floor(w) + 'px)">' + dedans.map(function (f, i) { return f(w - 16, h - 40, h); }).join('') + '</div>';
  }
  T.forme = function (m) {
    var st = { pos: 0 }, k = bornes([m.parties.A, m.parties.B]), n = m.ordre.length;
    function partie(x, sel, fin) { joue(m.parties[x], { bpm: m.bpm, timbre: m.timbre, sur: allume(sel), fin: fin }); }
    function deLa(i, seul) { var c = $('.case[data-i="' + i + '"]'); partie(m.ordre[i], '.case[data-i="' + i + '"]', function () { var z = $('.case[data-i="' + i + '"]'); if (z) z.classList.remove('joue-la'); if (!seul && i + 1 < n) deLa(i + 1); }); if (c) c.classList.add('joue-la'); }
    function ref(x, fin) { var p = $('.partie.' + x); partie(x, '[data-nom="ref' + x + '"]', function () { var q = $('.partie.' + x); if (q) q.classList.remove('joue-la'); if (fin) fin(); }); if (p) p.classList.add('joue-la'); }
    var moi = {
      dessine: function () {
        bas.innerHTML = paletteAB(m, false);
        scene.innerHTML = cases(m, n, m.ordre.map(function (x, i) { return function (w, h, H) { var f = i < st.pos; return '<button type="button" class="case' + (f ? ' ' + x : i === st.pos ? ' active' : '') + '" data-i="' + i + '" data-k="c' + i + '" style="height:' + Math.floor(H) + 'px" aria-label="Écouter la partie numéro ' + (i + 1) + (f ? ', ' + x : '') + '"><b>' + (f ? x : i + 1) + '</b>' + ruban(m.parties[x], w, h, { min: k.min, max: k.max }) + '</button>'; }; }));
      },
      ecoute: function (debut) { if (debut) ref('A', function () { plusTard(function () { ref('B', function () { plusTard(function () { deLa(0); }, 600); }); }, 400); }); else deLa(st.pos); },
      clic: function (b) {
        moi.commence = true; taire();
        if (b.dataset.e) { ref(b.dataset.e); return; }
        if (b.classList.contains('case')) { deLa(+b.dataset.i, true); return; }
        if (!b.dataset.x) return;
        if (b.dataset.x !== m.ordre[st.pos]) { rate(b, m.aide); return; }
        stop(); st.pos++; effet('plop'); rendre(); relance($('.case[data-i="' + (st.pos - 1) + '"]'), 'joli');
        if (st.pos >= n) gagne(m.apres, scene);
      },
      indice: function () { var x = m.ordre[st.pos]; return { bon: ['.poser[data-x="' + x + '"]'], faux: ['.poser[data-x="' + (x === 'A' ? 'B' : 'A') + '"]'] }; }
    };
    return moi;
  };
  T.plan = function (m) {
    var st = { p: [] }, k = bornes([m.parties.A, m.parties.B]), moi;
    function tout(sur, fin, i) { i = i || 0; if (i >= st.p.length) { if (fin) fin(); return; } var c = $('.case[data-i="' + i + '"]'); joue(m.parties[st.p[i]], { bpm: m.bpm, timbre: m.timbre, basse: accomp(st.p[i] === 'B' ? 'pompe' : 'arpege', 8), sur: allume('.case[data-i="' + i + '"]'), fin: function () { var z = $('.case[data-i="' + i + '"]'); if (z) z.classList.remove('joue-la'); tout(sur, fin, i + 1); } }); if (c) c.classList.add('joue-la'); }
    return (moi = {
      dessine: function () {
        bas.innerHTML = '<div class="plateau">' + paletteAB(m, st.p.length >= m.n) + '<button type="button" class="btn vert" id="valider" data-k="v"' + (st.p.length === m.n ? '' : ' disabled') + '>' + OK + '<span>C’est ma chanson</span></button></div>';
        var l = []; for (var i = 0; i < m.n; i++) l.push(i);
        scene.innerHTML = cases(m, m.n, l.map(function (i) { return function (w, h, H) { var x = st.p[i]; return x ? '<button type="button" class="case ' + x + '" data-i="' + i + '" data-r="' + i + '" data-k="c' + i + '" style="height:' + Math.floor(H) + 'px" aria-label="Enlever la partie ' + (i + 1) + ', ' + x + '"><b>' + x + '</b>' + ruban(m.parties[x], w, h, { min: k.min, max: k.max }) + '</button>' : '<span class="case vide" style="height:' + Math.floor(H) + 'px"><b>' + (i + 1) + '</b></span>'; }; }));
      },
      ecoute: function (debut) { if (st.p.length) tout(); else if (debut) return; },
      clic: function (b) {
        moi.commence = true; taire();
        if (b.dataset.e) { joue(m.parties[b.dataset.e], { bpm: m.bpm, timbre: m.timbre, sur: allume('[data-nom="ref' + b.dataset.e + '"]') }); return; }
        if (b.dataset.x && st.p.length < m.n) { stop(); st.p.push(b.dataset.x); effet('plop'); rendre(); return; }
        if (b.dataset.r) { stop(); st.p.splice(+b.dataset.r, 1); effet('plop'); rendre(); return; }
        if (b.id !== 'valider' || st.p.length < m.n) return;
        var nb = st.p.filter(function (x) { return x === 'B'; }).length;
        if (nb < 2 || nb === m.n) { rate(scene.firstChild, m.aide); return; }
        gagne(m.apres, scene, function (fin) { tout(null, fin); });
      },
      indice: function () { var n = st.p.length; if (n === m.n) { if (st.p.indexOf('B') < 0) return { bon: ['.case[data-r="4"]', '.case[data-r="3"]', '.poser[data-x="B"]', '.poser[data-x="B"]'], faux: ['#valider'] }; return { bon: ['#valider'], faux: null }; } return { bon: ['.poser[data-x="A"]'], faux: null }; }
    });
  };

  // la basse de chaque mesure
  T.basse = function (m) {
    var st = { pos: 0, faux: {}, essai: null }, n = m.mesures.length, k = bornes(m.mesures);
    function mesure(i, x, fin) { joue(m.mesures[i], { bpm: m.bpm, timbre: m.timbre, basse: x ? [{ m: M.BASSES[x], t: 0, d: 2 }, { m: M.BASSES[x], t: 2, d: 2 }] : [], basseTimbre: 'guitare', sur: allume('.mes[data-i="' + i + '"]'), fin: fin }); }
    function tout(fin) { var a = M.colle.apply(null, m.mesures), b = []; m.suite.forEach(function (x, i) { if (i < st.pos) b.push({ m: M.BASSES[x], t: i * 4, d: 2 }, { m: M.BASSES[x], t: i * 4 + 2, d: 2 }); }); var nn = 0, rep = []; m.mesures.forEach(function (z, i) { z.forEach(function (_, j) { rep.push([i, j]); }); }); joue(a, { bpm: m.bpm, timbre: m.timbre, basse: b, sur: function (i, ms) { allume('.mes[data-i="' + rep[i][0] + '"]')(rep[i][1], ms); }, fin: fin }); }
    var moi = {
      dessine: function () {
        bas.innerHTML = '<div class="plateau basses">' + im('aBasse') + '<div class="bulles n' + m.choix.length + '">' + m.choix.map(function (x) { return '<button type="button" class="bul gr' + (st.faux[x] ? ' faux' : '') + '" data-b="' + x + '" data-k="b' + x + '" style="--c:' + M.couleur(M.BASSES[x]) + '"' + (st.faux[x] ? ' disabled' : '') + ' aria-label="Basse ' + x + '">' + x + '</button>'; }).join('') + '</div></div>';
        var b = place(), cols = n === 2 || b.W > b.H * 1.3 ? n : 2, l = n / cols, w = Math.min((b.W - (cols - 1) * 8) / cols, 340), h = Math.min((b.H - (l - 1) * 8) / l, 280);
        scene.innerHTML = '<div class="plan" style="grid-template-columns:repeat(' + cols + ',' + Math.floor(w) + 'px)">' + m.mesures.map(function (a, i) {
          var x = i < st.pos ? m.suite[i] : i === st.pos ? st.essai : null;
          return '<div class="mes' + (i === st.pos ? ' active' : '') + '" data-i="' + i + '" style="height:' + Math.floor(h) + 'px">' + ruban(a, w - 12, h - 62, { min: k.min, max: k.max, noms: true }) + '<span class="socle' + (x ? ' plein" style="--c:' + M.couleur(M.BASSES[x]) + '">' + x : '">?') + '</span></div>';
        }).join('') + '</div>';
      },
      ecoute: function () { tout(); },
      clic: function (b) {
        if (!b.dataset.b) return;
        var x = b.dataset.b, i = st.pos; moi.commence = true; taire(); st.essai = x; rendre(); jeu.bloque = true;
        mesure(i, x, function () {
          jeu.bloque = false; st.essai = null;
          if (x !== m.suite[i]) { st.faux[x] = 1; rate($('.mes[data-i="' + i + '"]'), m.aide); plusTard(rendre, 500); return; }
          st.pos++; st.faux = {}; effet('plop'); rendre();
          if (st.pos >= n) gagne(m.apres, scene, tout);
        });
      },
      indice: function () { var x = m.suite[st.pos], f = m.choix.filter(function (y) { return y !== x && !st.faux[y]; })[0]; return { bon: ['.bul[data-b="' + x + '"]'], faux: f ? ['.bul[data-b="' + f + '"]'] : null }; }
    };
    return moi;
  };
  // trois accompagnements à essayer ; on garde celui qu'on aime
  T.accomp = function (m) {
    var st = { x: 'rien', vus: {} }, L = ['bourdon', 'pompe', 'arpege'], moi;
    function ecoute() { joue(m.air, { bpm: m.bpm, timbre: m.timbre, basse: accomp(st.x, M.duree(m.air)), sur: allume('#scene') }); }
    return (moi = {
      dessine: function () {
        var nb = Object.keys(st.vus).length;
        bas.innerHTML = '<div class="plateau"><div class="opts n3">' + L.map(function (x) { return '<button type="button" class="opt' + (st.x === x ? ' choisie' : '') + '" data-a="' + x + '" data-k="a' + x + '" aria-pressed="' + (st.x === x) + '">' + im(x) + '<span class="t">' + M.ACCOMP[x].nom + '</span></button>'; }).join('') + '</div><button type="button" class="btn vert" id="valider" data-k="v"' + (nb >= 3 ? '' : ' disabled') + '>' + OK + '<span>Je garde</span></button></div>';
        var b = place(), w = Math.min(b.W, 780), pas = M.ACCOMP[st.x].pas, sous = [], t, hb = Math.min(b.H * 0.36, 130), dur = M.duree(m.air);
        for (t = 0; t < dur; t += 4) pas.forEach(function (p) { sous.push({ m: p[0][0], d: p[2] }); });
        scene.innerHTML = '<div class="cartes-son">' + ruban(m.air, w, Math.min(b.H - hb - 8, 230), { noms: (w - 24) / dur > 30 }) + (sous.length ? ruban(sous, w, hb, { min: 46, max: 62, cl: 'grave' }) : '<div class="ruban grave" style="width:' + Math.floor(w) + 'px;height:' + Math.floor(hb) + 'px"></div>') + '</div>';
      },
      ecoute: ecoute,
      clic: function (b) {
        moi.commence = true; taire();
        if (b.dataset.a) { st.x = b.dataset.a; st.vus[st.x] = 1; rendre(); ecoute(); return; }
        if (b.id === 'valider') gagne(m.apres, scene);
      },
      indice: function () { var r = L.filter(function (x) { return !st.vus[x]; })[0]; return { bon: [r ? '.opt[data-a="' + r + '"]' : '#valider'], faux: null }; }
    });
  };

  /* ───────── l'atelier : composer librement ───────── */
  function toutAir(x, ordre) { var r = []; (ordre || x.ordre).forEach(function (k) { r = r.concat(tenir(M.partie(x, k))); }); return r; }
  function tenir(p) {                        // une note tient jusqu'à la suivante, deux temps au plus (les flûtes respirent)
    var r = [], i; for (i = 0; i < p.length; i++) { if (p[i].m !== null && p[i + 1] && p[i + 1].m === null) { r.push({ m: p[i].m, d: 2, i: i }); i++; } else r.push({ m: p[i].m, d: 1, i: i }); } return r;
  }
  var brouillon = { 4: null, 7: null, 9: null };
  T.atelier = function () {
    var x = brouillon[age] || (brouillon[age] = memo.brouillon[age] || M.airVide(age)), st = { k: 0, tiroir: -1, liste: false, avant: null, prise: null, retour: null }, moi;
    function g() { return M.GAMMES[x.gamme].notes; }
    function garderAvant() { st.efface = false; st.avant = JSON.stringify(x); }
    function mot(t, h) { $('#texte').innerHTML = t; $('#tete').innerHTML = D.tete(h || ''); jeu.parle = t; }
    function colonne(i) { return $('.col[data-c="' + i + '"]'); }
    function ecoute(seul) {
      var ordre = seul ? [st.k] : x.ordre, a = toutAir(x, ordre), vues = [];
      if (!M.compteNotes(x) || !a.some(function (n) { return n.m !== null; })) { mot('Pose d’abord quelques bulles' + NB + ': touche le ruban, en haut ou en bas.', 'oups'); parler(jeu.parle); return; }
      ordre.forEach(function (k) { tenir(M.partie(x, k)).forEach(function (n) { vues.push([k, n.i]); }); });
      taire();
      joue(a, { bpm: M.TEMPOS[x.tempo], timbre: x.timbre, basse: accomp(x.accomp, M.duree(a)), sur: function (i, ms) {
        var v = vues[i]; if (v[0] !== st.k) montre(v[0]);
        var c = $('.col[data-c="' + v[1] + '"] .b'); if (c) { c.classList.add('on'); setTimeout(function () { c.classList.remove('on'); }, Math.max(140, ms * 0.8)); }
      }, fin: function () { revient(); boutonJoue(); } });
      if (st.retour === null) st.retour = st.k;
      boutonJoue();
    }
    // pendant l'écoute, le ruban suit la chanson sans refaire les boutons (un doigt est peut-être dessus) ; ensuite il revient à la partie choisie
    function montre(k) {
      var r = $('.ruban-a'), i; st.k = k; if (!r) return;
      r.classList.remove('pA', 'pB', 'pC'); r.classList.add('p' + 'ABC'[k]); for (i = 0; i < M.PAS; i++) dessineCol(i);
      $$('[data-o="part"]').forEach(function (b) { var oui = +b.dataset.v === k; b.classList.toggle('choisie', oui); b.setAttribute('aria-pressed', oui); });
    }
    function revient() { var k = st.retour; st.retour = null; if (k !== null && k !== st.k) montre(k); }
    function boutonJoue() { var b = $('#jouer'); if (b) b.innerHTML = (lecture ? ARRET : LIRE) + '<span>' + (lecture ? 'Stop' : 'Joue' + NB + '!') + '</span>'; }
    function rang(i, y) { var c = colonne(i).getBoundingClientRect(), n = g().length; return Math.max(0, Math.min(n - 1, n - 1 - Math.floor((y - c.top) / c.height * n))); }
    function pose(i, r, chante) { if (x.parts[st.k][i] === r) return; x.parts[st.k][i] = r; dessineCol(i); if (chante !== false && r >= 0) une(x.timbre, g()[r], 0.35); boutons(); }
    function hcol() { var c = $('.grille'); return c ? c.clientHeight : 200; }
    function bulleHTML(i) { var r = x.parts[st.k][i], n = g().length, h = hcol() / n; return r < 0 ? '' : '<span class="b" style="--y:' + ((n - 1 - r + 0.5) * h).toFixed(1) + 'px;--hb:' + (h * 1.02).toFixed(1) + 'px;--c:' + M.couleur(g()[r]) + '">' + (age !== 4 ? '<b>' + M.nom(g()[r]) + '</b>' : '') + '</span>'; }
    function dessineCol(i) { var c = colonne(i), r = x.parts[st.k][i]; if (!c) return; c.innerHTML = bulleHTML(i); c.setAttribute('aria-valuenow', r + 1); c.setAttribute('aria-valuetext', r < 0 ? 'vide' : M.nom(g()[r])); }
    function boutons() { memo.brouillon[age] = x; noter(); var n = M.compteNotes(x); ['#garder', '#gomme', '#dedans'].forEach(function (s) { var b = $(s); if (b) b.disabled = s === '#gomme' ? !n && !st.efface : n < 3; }); }
    function rad(nom, vals, act, imgs, noms) { return '<div class="rang-o ' + nom + '" role="group" aria-label="' + noms.titre + '">' + vals.map(function (v, i) { return '<button type="button" class="petit-o' + (v === act ? ' choisie' : '') + '" data-o="' + nom + '" data-v="' + i + '" data-k="' + nom + i + '" aria-pressed="' + (v === act) + '" aria-label="' + attr(noms[i]) + '">' + (imgs ? im(imgs[i]) : vals[i]) + '</button>'; }).join('') + '</div>'; }
    function outils() {
      var s = '<div class="outils"><div class="rang-o gros"><button type="button" class="btn vert" id="jouer" data-k="j"></button>' +
        '<button type="button" class="btn clair carre" id="de" data-k="de" aria-label="Une idée de Picot">' + D.tete('joie') + '</button>' +
        '<button type="button" class="btn clair carre" id="gomme" data-k="g" aria-label="Effacer, ou revenir en arrière">' + D.svg('<g transform="rotate(-35 50 50)"><rect x="14" y="32" width="72" height="36" rx="8" fill="#ee6a55"/><path d="M14 40q0-8 8-8h22v36H22q-8 0-8-8z" fill="#fbe9c6"/></g><path d="M20 90h60" stroke="#b9a7b8" stroke-width="6" stroke-linecap="round"/>') + '</button>' +
        '<button type="button" class="btn or carre" id="garder" data-k="ga" aria-label="Garder cet air dans un tiroir">' + D.svg('<rect x="10" y="44" width="80" height="44" rx="8" fill="#7f492b"/><rect x="18" y="54" width="64" height="26" rx="5" fill="#cf9058"/><circle cx="50" cy="67" r="5" fill="#33243f"/><path d="M50 8v28M38 25l12 13 12-13" fill="none" stroke="#33243f" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"/>') + '</button>' +
        '<button type="button" class="btn clair carre" id="tiroirs" data-k="ti" aria-label="Mes airs gardés">' + D.un('aPareil') + '</button></div>';
      s += rad('timbre', M.TIMBRES, x.timbre, M.TIMBRES, { titre: 'Le son', 0: 'Boîte à musique', 1: 'Flûte', 2: 'Xylophone', 3: 'Guitare', 4: 'Accordéon' });
      s += '<button type="button" class="btn or petit" id="dedans" data-k="dd" aria-label="Mettre cet air dans la boîte à musique">' + im('boite') + '<span>Dans la boîte</span></button>';
      s += rad('tempo', [0, 1, 2], x.tempo, ['tortue', 'chatMarche', 'lievre'], { titre: 'La vitesse', 0: 'Lentement', 1: 'Tranquillement', 2: 'Vite' });
      s += rad('accomp', ['rien', 'bourdon', 'pompe', 'arpege'], x.accomp, ['rien', 'bourdon', 'pompe', 'arpege'], { titre: 'L’accompagnement', 0: 'Sans accompagnement', 1: 'Un bourdon', 2: 'Une pompe', 3: 'Un arpège' });
      if (age !== 4) s += '<div class="rang-o parties" role="group" aria-label="Les parties">' + ['A', 'B', 'C'].map(function (l, i) { return '<button type="button" class="petit-o lettre p' + l + (st.k === i ? ' choisie' : '') + '" data-o="part" data-v="' + i + '" data-k="part' + i + '" aria-pressed="' + (st.k === i) + '" aria-label="Écrire la partie ' + l + '">' + l + '</button>'; }).join('') + '<button type="button" class="petit-o large" data-o="gamme" data-v="0" data-k="gam" aria-label="Changer de gamme : ' + M.GAMMES[x.gamme].nom + '">' + M.GAMMES[x.gamme].nom + '</button></div>' +
        '<div class="rang-o plan-a" role="group" aria-label="Le plan de la chanson"><span class="etq">Plan</span>' + x.ordre.map(function (o, i) { return '<button type="button" class="puce p' + 'ABC'[o] + '" data-o="oter" data-v="' + i + '" data-k="ot' + i + '" aria-label="Partie ' + 'ABC'[o] + ', enlever">' + 'ABC'[o] + '</button>'; }).join('') + (x.ordre.length < 6 ? '<button type="button" class="puce plus" data-o="plus" data-v="0" data-k="pl" aria-label="Ajouter la partie ' + 'ABC'[st.k] + ' au plan">+</button>' : '') + '</div>';
      return s + '</div>';
    }
    function listeHTML() {
      var b = place(), w = Math.min(230, (b.W - 30) / (b.W > 620 ? 3 : 2)), h = Math.max(70, Math.min(150, (b.H - 90) / (b.W > 620 ? 2 : 3)));
      return '<div class="tiroirs"><div class="commode" style="grid-template-columns:repeat(' + (b.W > 620 ? 3 : 2) + ',' + Math.floor(w) + 'px)">' + [0, 1, 2, 3, 4, 5].map(function (i) {
        var a = memo.airs[age][i];
        return a ? '<div class="tiroir ouvert" style="height:' + Math.floor(h) + 'px"><button type="button" class="ouvre" data-o="ouvrir" data-v="' + i + '" data-k="ou' + i + '" aria-label="Ouvrir et écouter l’air ' + (i + 1) + '">' + ruban(tenir(M.partie(a, premier(a))), w - 72, h - 24, { min: 70, max: 86 }) + im(a.timbre) + '</button><button type="button" class="jette" data-o="jeter" data-v="' + i + '" data-k="je' + i + '" aria-label="Vider le tiroir ' + (i + 1) + '">' + (st.jeter === i ? OK : '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 7h14M9 7V4h6v3M7 7l1 13h8l1-13" fill="none"/></svg>') + '</button></div>'
          : '<div class="tiroir" style="height:' + Math.floor(h) + 'px"><i class="bouton-t"></i></div>';
      }).join('') + '</div><div class="rang-o"><button type="button" class="btn clair" id="fermer" data-k="fe">' + im('aBulles') + '<span>Retour au ruban</span></button><button type="button" class="btn clair" id="nouveau" data-k="nv">' + im('aAtelier') + '<span>Ruban neuf</span></button></div></div>';
    }
    function premier(a) { for (var i = 0; i < a.parts.length; i++) if (a.parts[i].some(function (y) { return y >= 0; })) return i; return 0; }
    moi = {
      dessine: function () {
        corps.classList.toggle('liste-ouverte', st.liste);
        if (st.liste) { bas.innerHTML = ''; scene.innerHTML = listeHTML(); return; }
        bas.innerHTML = outils(); boutonJoue();
        var b = place(), n = g().length, i, s = '';
        for (i = 0; i < M.PAS; i++) s += '<div class="col" role="slider" tabindex="0" data-c="' + i + '" data-k="col' + i + '" aria-orientation="vertical" aria-valuemin="0" aria-valuemax="' + n + '" aria-label="Temps ' + (i + 1) + '"></div>';
        scene.innerHTML = '<div class="ruban-a p' + 'ABC'[st.k] + '" style="width:' + Math.floor(Math.min(b.W, 900)) + 'px;height:' + Math.floor(Math.min(b.H, 560)) + 'px;--n:' + n + '"><div class="grille">' + s + '</div></div>';
        for (i = 0; i < M.PAS; i++) dessineCol(i);
        boutons();
      },
      ecoute: null,
      bas: function (e) {
        var c = e.target.closest('.col'); if (!c || (e.button && e.button > 0)) return;
        e.preventDefault(); audio(); taire(); stop(); st.retour = null; boutonJoue(); garderAvant();
        var i = +c.dataset.c, r = rang(i, e.clientY); st.prise = { i: i, id: e.pointerId, y: e.clientY, ote: x.parts[st.k][i] === r, bouge: false };
        c.focus({ preventScroll: true });
        if (!st.prise.ote) pose(i, r);
      },
      bouge: function (e) {
        var p = st.prise; if (!p || p.id !== e.pointerId) return;
        if (Math.abs(e.clientY - p.y) > 10) p.bouge = true; if (!p.bouge) return;
        pose(p.i, rang(p.i, e.clientY));
      },
      haut: function (e) { var p = st.prise; st.prise = null; if (p && p.ote && !p.bouge && e.type === 'pointerup') { effet('plop'); pose(p.i, -1); } },
      touche: function (e) {
        var c = document.activeElement; if (!c || !c.classList.contains('col')) return false;
        var i = +c.dataset.c, r = x.parts[st.k][i], n = g().length;
        if (e.key === 'ArrowUp' || e.key === 'ArrowDown') { garderAvant(); pose(i, r < 0 ? 0 : Math.max(0, Math.min(n - 1, r + (e.key === 'ArrowUp' ? 1 : -1)))); return true; }
        if (e.key === 'ArrowLeft' || e.key === 'ArrowRight') { var z = colonne(i + (e.key === 'ArrowRight' ? 1 : -1)); if (z) z.focus(); return true; }
        if (e.key === 'Delete' || e.key === 'Backspace' || e.key === '0') { garderAvant(); pose(i, -1); return true; }
        if (e.key === 'Enter' || e.key === ' ') { garderAvant(); pose(i, r < 0 ? 0 : -1); return true; }
        return false;
      },
      clic: function (b) {
        var o = b.dataset.o, v = +b.dataset.v, n; if (o !== 'jeter') st.jeter = -1;
        if (b.id === 'jouer') { if (lecture) { stop(); revient(); boutonJoue(); } else ecoute(); return; }
        stop(); revient(); taire();
        if (b.id === 'de') { garderAvant(); x.parts[st.k] = M.propose(hasard, x); rendre(); mot('Voici une idée. Change ce que tu veux, c’est ta mélodie' + NB + '!', 'joie'); ecoute(true); return; }
        if (b.id === 'gomme') {
          if (st.efface && st.avant) { st.efface = false; x = brouillon[age] = M.airPropre(JSON.parse(st.avant), age) || x; st.avant = null; effet('plop'); rendre(); mot('Ouf, ta mélodie est revenue' + NB + '!'); return; }
          garderAvant(); st.efface = true; x.parts[st.k] = M.airVide(4).parts[0]; effet('plop'); rendre(); mot('C’est effacé. Tu as changé d’avis' + NB + '? Touche encore la gomme.'); return;
        }
        if (b.id === 'garder') { garder(); return; }
        if (b.id === 'dedans') { memo.boite[age] = M.airPropre(JSON.parse(JSON.stringify(x)), age); noter(); effet('piece'); mot('Ton air est dans la boîte à musique' + NB + '! Va l’écouter sur l’établi.', 'joie'); parler(jeu.parle); terminer(); return; }
        if (b.id === 'tiroirs') { st.liste = true; effet('tiroir'); rendre(); mot(memo.airs[age].some(Boolean) ? 'Tes airs sont rangés ici. Touche un tiroir pour l’ouvrir et l’écouter.' : 'Les tiroirs sont vides. Garde un air, et il viendra ici.'); return; }
        if (b.id === 'fermer') { st.liste = false; rendre(); mot(ACCUEIL()); return; }
        if (b.id === 'nouveau') { garderAvant(); x = brouillon[age] = M.airVide(age); st.k = 0; st.tiroir = -1; st.liste = false; rendre(); mot(ACCUEIL()); return; }
        if (o === 'timbre') { x.timbre = M.TIMBRES[v]; rendre(); une(x.timbre, 72, 0.5); return; }
        if (o === 'tempo') { x.tempo = v; effet('clic'); rendre(); return; }
        if (o === 'accomp') { x.accomp = ['rien', 'bourdon', 'pompe', 'arpege'][v]; effet('clic'); rendre(); if (M.compteNotes(x)) ecoute(true); return; }
        if (o === 'part') { st.k = v; st.efface = false; effet('clic'); rendre(); mot('Tu écris la partie ' + 'ABC'[v] + '. Avec le +, ajoute-la au plan de ta chanson.'); return; }
        if (o === 'plus') { if (x.ordre.length < 6) x.ordre.push(st.k); effet('plop'); rendre(); return; }
        if (o === 'oter') { if (x.ordre.length > 1) x.ordre.splice(v, 1); else mot('Il faut garder au moins une partie dans le plan.', 'oups'); effet('plop'); rendre(); return; }
        if (o === 'gamme') {
          var de = g(), vers = x.gamme === 'penta' ? 'majeur' : 'penta', gr = M.GAMMES[vers].notes; garderAvant();
          x.parts = x.parts.map(function (p) { return p.map(function (y) { if (y < 0) return -1; var q = 0; gr.forEach(function (m, i) { if (Math.abs(m - de[y]) < Math.abs(gr[q] - de[y])) q = i; }); return q; }); });
          x.gamme = vers; effet('clic'); rendre(); mot(M.GAMMES[vers].dit); return;
        }
        if (o === 'ouvrir') { x = brouillon[age] = M.airPropre(JSON.parse(JSON.stringify(memo.airs[age][v])), age); st.tiroir = v; st.k = premier(x); st.liste = false; st.avant = null; rendre(); mot('Voici ton air. Tu peux l’écouter, ou le changer.'); ecoute(); return; }
        if (o === 'jeter') { if (st.jeter !== v) { st.jeter = v; rendre(); mot('Vider ce tiroir' + NB + '? Touche encore pour dire oui.', 'oups'); parler(jeu.parle); return; } st.jeter = -1; memo.airs[age][v] = null; if (st.tiroir === v) st.tiroir = -1; noter(); effet('plop'); rendre(); mot('Le tiroir est vide.'); }
      },
      indice: function () { return { bon: null, faux: null }; }
    };
    function garder() {
      var t = st.tiroir, i; for (i = 0; i < M.TIROIRS && t < 0; i++) if (!memo.airs[age][i]) t = i;
      if (t < 0) { st.liste = true; rendre(); mot('Les six tiroirs sont pleins. Vides-en un pour garder ton nouvel air.', 'oups'); parler(jeu.parle); return; }
      while (memo.airs[age].length < t) memo.airs[age].push(null);
      memo.airs[age][t] = M.airPropre(JSON.parse(JSON.stringify(x)), age); st.tiroir = t;
      var ok = noter(); effet('tiroir'); eclats(innerWidth / 2, innerHeight / 2, 14);
      mot(ok ? 'C’est rangé dans le tiroir ' + (t + 1) + '. Tu pourras le réécouter quand tu veux.' : 'Je le garde jusqu’à la fin de la partie, mais ce navigateur ne retient rien.', 'joie'); parler(jeu.parle); terminer();
    }
    // à 7 ans, garder son premier air (ou le mettre dans la boîte) rapporte la dernière pièce
    function terminer() { if (!jeu.m.libre && !estFait(jeu.m)) { jeu.bloque = true; plusTard(function () { jeu.erreurs = 0; feter(); }, 1900); } }
    function ACCUEIL() { return age === 4 ? 'Touche le ruban pour poser des bulles. En haut, c’est aigu. En bas, c’est grave.' : 'Touche le ruban pour poser une note, glisse pour la changer, retouche-la pour l’enlever.'; }
    setTimeout(function () { if (jeu.T === moi) consigne(ACCUEIL(), ''); }, 0);
    return moi;
  };

  /* ───────── la fête : une pièce revient dans la boîte ───────── */
  function jour() { var d = new Date(); return d.getFullYear() + '-' + (d.getMonth() + 1) + '-' + d.getDate(); }
  function feter() {
    var m = jeu.m, deja = estFait(m), nb, e = jeu.erreurs === 0 ? 3 : jeu.erreurs <= 3 ? 2 : 1, avant = grade().rang, paquet = '', raison, suivant = -1, or = jeu.oreille && m.oreille && !memo.or[age][m.id], promu, tout;
    toutArreter(); jeu.m = m;
    if (!deja) { try { if (joueur()) JR.resultat(jeu.erreurs <= 3); } catch (x) { /* sans joueur */ } }      // l'avis d'abord : la sauvegarde ferait compter la réussite deux fois
    memo.etoiles[age][m.id] = Math.max(e, memo.etoiles[age][m.id] || 0); if (!deja) memo.fait[age].push(m.id); if (or) memo.or[age][m.id] = 1;
    nb = memo.fait[age].length; tout = !deja && finie(age); promu = grade().rang > avant;
    // toutes les trois pièces, et quand la boîte est réparée : un paquet de cartes, une seule fois par palier et par âge
    raison = 'melodies-' + age + '-' + nb;
    if (!deja && (nb % 3 === 0 || tout) && !memo.paquets[raison]) { try { if (window.Paquet && window.Paquet.donner) paquet = window.Paquet.donner(age === 4 ? '4' : '7', raison) || ''; } catch (x) { paquet = ''; } if (paquet) memo.paquets[raison] = 1; }
    noter();
    activites.some(function (a, i) { if (!a.libre && !estFait(a)) { suivant = i; return true; } return false; });
    montrer('fete');
    $('#fete').innerHTML = '<div class="fete-g"><div class="boite' + (tout ? ' finie' : '') + '" id="boiteFete">' + D.boite(pieces(age)) + '</div><div class="picot">' + D.picot('joie') + '</div></div>' +
      '<div class="fete-d"><h2>' + (tout ? 'La boîte est réparée' + NB + '!' : deja ? 'Bravo' + NB + '!' : 'Une pièce retrouvée' + NB + '!') + '</h2>' + etoiles(e) +
      '<p>' + (deja ? 'Tu as encore de bonnes oreilles.' : 'Tu as retrouvé ' + '<b>' + M.PIECES[m.piece] + '</b>.') + (tout ? ' Écoute la ritournelle de Picot, avec toutes ses notes.' : '') + (promu ? ' Ton nouveau titre' + NB + ': <b>' + grade().nom + '</b>.' : '') + (or ? ' Et tu gagnes <b>l’oreille d’or</b>' + NB + ': tu as tout trouvé sans regarder.' : '') + '</p>' +
      (paquet ? '<p class="cadeau">' + im('cadeau') + '<a class="btn or" href="' + attr(paquet) + '">Ouvrir mon paquet de cartes</a></p>' : '') +
      '<div class="suites">' + (suivant >= 0 ? '<button type="button" class="btn vert" id="suite" data-i="' + suivant + '">' + im(icone(activites[suivant])) + '<span>' + activites[suivant].nom + '</span></button>' : '<button type="button" class="btn vert" id="suite" data-i="' + (activites.length - 1) + '">' + im('aAtelier') + '<span>Mon atelier</span></button>') +
      '<button type="button" class="btn clair" id="encore">Rejouer</button><button type="button" class="btn clair" id="retourEtabli">L’établi</button></div></div>';
    effet('piece'); eclats(innerWidth * 0.3, innerHeight * 0.4, tout ? 40 : 22);
    var pc = $$('#boiteFete .pc-' + m.piece); if (!deja) pc.forEach(function (z) { z.classList.add('neuve'); });
    parler((tout ? 'La boîte est réparée' + NB + '! ' : 'Bravo' + NB + '! ') + (deja ? '' : 'Tu as retrouvé ' + M.PIECES[m.piece] + '. ') + (paquet ? 'Et tu gagnes un paquet de cartes. ' : '') + (age === 4 ? 'Écoute la boîte, puis touche le bouton vert pour continuer.' : 'Écoute la boîte.'), function () { if (document.body.dataset.ecran === 'fete' && !lecture) jouerBoite($('#boiteFete'), false, function () { if (tout) eclats(innerWidth * 0.3, innerHeight * 0.4, 40); }); });
  }

  /* ───────── les commandes ───────── */
  function clavier(e) { return e.detail === 0; }
  $('#age4').addEventListener('click', function () { audio(); choisirAge(serieDe(4)); });
  $('#age7').addEventListener('click', function () { audio(); choisirAge(serieDe(7)); });
  $('#plusFacile').addEventListener('click', function () { audio(); choisirAge(age === 9 ? 7 : 4); }); $('#plusDifficile').addEventListener('click', function () { audio(); choisirAge(age === 4 ? 7 : 9); });
  $('#maison').addEventListener('click', function (e) { audio(); if (document.body.dataset.ecran === 'etabli') accueil(); else etabli({ i: jeu.k, clavier: clavier(e) }); });
  $('#reecouter').addEventListener('click', function () { audio(); stop(); parler(CHOISIR); });
  $('#laBoite').addEventListener('click', function () { audio(); jouerBoite(this, !!memo.boite[age] && this.dataset.mien === '1'); });
  $('#airs').addEventListener('click', function (e) { var b = e.target.closest('[data-air]'); if (!b) return; audio(); var x = $('#laBoite'); stop(); x.classList.remove('marche'); x.dataset.mien = b.dataset.air === 'moi' ? '1' : ''; jouerBoite(x, b.dataset.air === 'moi'); });
  $('#liste').addEventListener('click', function (e) { var b = e.target.closest('.mission'); if (b) { audio(); lancer(+b.dataset.i); } });
  $('#fete').addEventListener('click', function (e) { var b = e.target.closest('button'); if (!b) return; audio(); if (b.id === 'suite') lancer(+b.dataset.i); else if (b.id === 'encore') lancer(jeu.k); else if (b.id === 'retourEtabli') etabli({ i: jeu.k, clavier: clavier(e) }); });
  $('#tete').addEventListener('click', function () { audio(); if (jeu.bloque) return; stop(); $('#texte').innerHTML = jeu.parle; parler(jeu.parle); });
  $('#ecouter').addEventListener('click', ecouter);
  $('#son').addEventListener('click', function () {
    memo.muet = !memo.muet; noter(); audio(); volume(); if (memo.muet) taire(); son(); if (jeu.m && document.body.dataset.ecran === 'jeu' && !lecture && !jeu.bloque) rendre();
  });
  function son() { document.body.classList.toggle('muet', memo.muet); $('#son').setAttribute('aria-pressed', memo.muet ? 'true' : 'false'); $('#son').setAttribute('aria-label', memo.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#yeux').addEventListener('click', function () {
    audio(); memo.aveugle = !memo.aveugle; noter(); yeux(); if (!memo.aveugle) jeu.oreille = false; if (jeu.bloque) return;
    if (jeu.T) { rendre(); $('#texte').innerHTML = memo.aveugle ? 'À l’oreille seule' + NB + '! Les hauteurs sont cachées. Termine sans erreur pour gagner l’oreille d’or.' : jeu.parle; if (memo.aveugle) parler($('#texte').textContent); }
  });
  corps.addEventListener('click', function (e) { var b = e.target.closest('button'); if (!b || b.disabled || !corps.contains(b) || !jeu.T || jeu.bloque) return; if (fantome) { fantome = false; return; } audio(); jeu.T.clic(b, e); });
  document.addEventListener('keydown', function (e) { if (e.ctrlKey || e.metaKey || e.altKey || !jeu.T || jeu.bloque || document.body.dataset.ecran !== 'jeu' || !jeu.T.touche) return; audio(); if (jeu.T.touche(e)) e.preventDefault(); });

  // glisser (une bulle vers un étage, la manivelle, une note sur le ruban de l'atelier)
  var glisse = null, fantome = false;
  corps.addEventListener('pointerdown', function (e) {
    fantome = false; if (!jeu.T || jeu.bloque) return; audio();
    if (jeu.T.bas) jeu.T.bas(e);
    var g = jeu.T.glisse, p = g && e.target.closest(g.prise); if (p) glisse = { e: p, x: e.clientX, y: e.clientY, id: e.pointerId, parti: false };
  });
  document.addEventListener('pointermove', function (e) {
    if (jeu.T && jeu.T.bouge) jeu.T.bouge(e);
    if (!glisse || glisse.id !== e.pointerId) return;
    var dx = e.clientX - glisse.x, dy = e.clientY - glisse.y; if (!glisse.parti && Math.abs(dx) + Math.abs(dy) < 10) return;
    glisse.parti = true; glisse.e.classList.add('tenue'); glisse.e.style.transform = 'translate(' + dx + 'px,' + dy + 'px)';
  });
  function lache(e) {
    if (jeu.T && jeu.T.haut) jeu.T.haut(e);
    if (!glisse || glisse.id !== e.pointerId) return;
    var g = glisse, c = null; glisse = null; if (!g.parti) return;
    fantome = true; setTimeout(function () { fantome = false; }, 60);
    g.e.style.pointerEvents = 'none'; if (e.type === 'pointerup' && jeu.T && jeu.T.glisse) { var v = document.elementFromPoint(e.clientX, e.clientY); c = v && v.closest(jeu.T.glisse.cible); }
    g.e.style.pointerEvents = ''; g.e.classList.remove('tenue'); g.e.style.transform = '';
    if (c && !jeu.bloque) jeu.T.glisse.pose(c);
  }
  document.addEventListener('pointerup', lache); document.addEventListener('pointercancel', lache);
  scene.addEventListener('contextmenu', function (e) { e.preventDefault(); });

  // l'écran tourne, la fenêtre change : on redessine à la bonne taille
  var tr = 0; window.addEventListener('resize', function () { clearTimeout(tr); tr = setTimeout(function () { if (document.body.dataset.ecran === 'jeu' && jeu.T) rendre(); }, 120); });
  // la page passe derrière : silence
  document.addEventListener('visibilitychange', function () { if (!document.hidden) { if (ctx) audio(); return; } if (document.hidden) { var f = jeu.bloque && lecture ? lecture.fin : null; stop(); taire(); if (ctx && ctx.suspend) ctx.suspend(); if (f) f(); $$('.boite.marche').forEach(function (b) { b.classList.remove('marche'); }); if (jeu.T && jeu.T.dessine && !jeu.bloque && document.body.dataset.ecran === 'jeu') rendre(); } });

  $('#boiteAccueil').innerHTML = D.boite({ roue: 1, ressort: 1, cylindre: 1, peigne: 1, manivelle: 1, danseuse: 1, miroir: 1, clochettes: 1 });
  $('#picotAccueil').innerHTML = D.picot(''); $('#age4 .dessin').innerHTML = D.un('aBulles'); $('#age7 .dessin').innerHTML = D.un('aEcho');
  if (window.speechSynthesis) { choisirVoix(); if (speechSynthesis.addEventListener) speechSynthesis.addEventListener('voiceschanged', choisirVoix); }
  son(); yeux(); accueil();
  window.JeuMelodies = { jeu: jeu, memo: memo, indice: function () { return jeu.T && jeu.T.indice ? jeu.T.indice() : null; }, enLecture: function () { return !!lecture; }, contexte: function () { return ctx ? ctx.state : 'aucun'; } };
})();
