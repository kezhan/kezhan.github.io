/* Le ciel des savoirs : le réseau (reseau.js) dessiné en profondeur. Un doigt déplace, pincer approche l'endroit pincé, deux doigts tournent, toucher une étoile y vole et raconte ce qui la relie aux autres.
 * Deux vues du même réseau : l'univers (chaque domaine est une galaxie) et les géants (une tour qui monte dans le temps, l'enfant tout en haut).
 * Une étoile brille fort quand l'enfant y est passé : un jeu où il a des points, une idée comprise, une carte gagnée. */
(function () {
  'use strict';
  var G = window.GEANTS, SA = window.SAVOIRS ? window.SAVOIRS.lire({ noms: window.LiensJeux.noms, histoires: window.Petites, defis: window.DEFIS, experiences: window.Experiences, notes: window.RecettesNotes, philo: window.Questions, regards: window.Donnees, recits: window.Recits, musiques: window.GrandesMusiques, oeuvres: window.GrandesOeuvres, scene: window.ToileScene, decouvertes: window.ToileDecouvertes, objets: window.OBJETS, toileObjets: window.ObjetsToile, liensObjets: window.OBJETS_LIENS }) : null, X = window.reseau(window.LiensJeux, window.Notions, CARTES, window.EVOLUTIONS, G, { savoirs: SA, fils: window.FILS, raisons: window.RAISONS }), T = X.etoiles, V = X.voisins, $ = function (s) { return document.querySelector(s); };
  var CALME = window.matchMedia('(prefers-reduced-motion: reduce)').matches, cv = $('#ciel'), g = cv.getContext('2d'), L = 0, H = 0, R = 1;
  var TEINTES = ['#ffb347', '#ff7f9f', '#c79bff', '#ff8f5a', '#5fe0a0', '#5fc8ff', '#e8c07a', '#7f9fff', '#ff9fe0', '#a8e05f'], SORTES = { domaine: 'Une galaxie', jeu: 'Un jeu', savoir: 'Une idée', carte: 'Une carte', gens: 'Une personne', histoire: 'Une petite histoire', defi: 'Un défi à faire', experience: 'Une expérience à faire', note: 'Une note à fabriquer', question: 'Une grande question', regard: 'Une façon de voir', recit: 'Un grand récit', musique: 'Une grande musique', oeuvre: 'Une grande œuvre', scene: 'Sur la scène', decouverte: 'Une grande découverte', moi: 'Toi' };
  function el(t, x, c) { var e = document.createElement(t); if (x !== undefined && x !== null) e.textContent = x; if (c) e.className = c; return e; }
  function bouton(x, c, f) { var b = el('button', x, c); b.type = 'button'; b.addEventListener('click', f); return b; }

  // l'enfant, et ce qu'il a déjà allumé (connues.js)
  var J = window.Joueurs || {}, C = window.CONNUES(X), moi = C.moi, joues = C.points, album = C.album, gagnees = C.gagnees;
  X.etoile('moi', { sorte: 'moi', nom: 'Moi', dit: 'Je suis ici. Chaque chose que j’apprends allume une étoile et tend un fil jusqu’à moi.', dom: -1 });
  var ids = Object.keys(T), allumees = 0, liees = 0;
  ids.forEach(function (i) { T[i].on = i === 'moi' || !!C.on[i]; });
  ids.forEach(function (i) { var e = T[i]; if (e.sorte === 'moi') return; if (e.sorte !== 'domaine') { liees++; if (e.on) allumees++; } });
  if (allumees) ids.forEach(function (i) { if (T[i].on && i !== 'moi' && (T[i].sorte === 'domaine' || T[i].sorte === 'gens')) X.fil('moi', i, T[i].sorte === 'gens' ? 'Cette personne est dans ton album.' : 'Tu y as déjà allumé des étoiles.', { moi: 1 }); });
  else [0, 3, 4, 8].forEach(function (i) { X.fil('moi', 'd:' + i, 'Tu peux commencer par ici.', { moi: 1 }); });
  $('#compte').textContent = allumees ? allumees + (allumees > 1 ? ' étoiles allumées' : ' étoile allumée') + ' sur ' + liees : liees + ' étoiles à allumer';

  // la place de chaque étoile, dans les deux vues : toujours la même (hasard à graine)
  var graine = 11; function has() { graine = graine * 16807 % 2147483647; return graine / 2147483647; }
  function sph(i, n) { var y = 1 - 2 * (i + 0.5) / n, r = Math.sqrt(1 - y * y), a = i * 2.39996; return [r * Math.cos(a), y, r * Math.sin(a)]; }
  function plus(a, b, k) { return [a[0] + b[0] * k, a[1] + b[1] * k, a[2] + b[2] * k]; }
  var rang = {}, P1 = {}, P2 = {}; P1.moi = [0, 0, 0];
  for (var d = 0; d < 10; d++) { var s0 = sph(d, 10); P1['d:' + d] = [s0[0] * 620, s0[1] * 430, s0[2] * 620]; }
  var combien = {}; ids.forEach(function (i) { if (T[i].sorte === 'jeu') combien[T[i].dom] = (combien[T[i].dom] || 0) + 1; });      // autant de places que de jeux : une place de trop, et tout le ciel disparaissait
  ids.forEach(function (i) { var e = T[i]; if (e.sorte !== 'jeu') return; var n = rang[e.dom] = (rang[e.dom] || 0) + 1, u = sph(n - 1, Math.max(19, combien[e.dom])); P1[i] = plus(P1['d:' + e.dom], u, 150 + 40 * has()); });
  window.Notions.notions.forEach(function (n, m) { var c = P1['d:' + ({ Physique: 4, 'Sciences de la vie': 4, 'Français': 3, Musique: 8 }[n.matiere] || 0)], l = Math.hypot(c[0], c[1], c[2]), u = c.map(function (x) { return x / l; }), a0 = m * 2.2; n.cases.forEach(function (x, k) { var a = a0 + k * 0.62, r = 60 + k * 9; P1['s:' + x.id] = [c[0] + u[0] * (90 + k * 34) + Math.cos(a) * r, c[1] + u[1] * (90 + k * 34) + Math.sin(a) * r + (m - 1) * 60, c[2] + u[2] * (90 + k * 34) + Math.sin(a + 1) * r]; }); });
  ids.forEach(function (i) { if (P1[i]) return; var v = V[i].filter(function (x) { return P1[x.vers] && x.vers !== 'moi'; }).slice(0, 3), c = [0, 0, 0]; v.forEach(function (x) { c = plus(c, P1[x.vers], 1 / v.length); }); var u = sph(Math.floor(has() * 40), 40); P1[i] = plus(plus(c, u, 62 + 30 * has()), c, 0.1); });
  // des étoiles qui se touchent s'écartent un peu
  for (var tour = 0; tour < 24; tour++) ids.forEach(function (a, n) { for (var m = n + 1; m < ids.length; m++) { var p = P1[a], q = P1[ids[m]], x = p[0] - q[0], y = p[1] - q[1], z = p[2] - q[2], l = Math.hypot(x, y, z) || 1; if (l < 58) { var k = (58 - l) / l / 4; p[0] += x * k; p[1] += y * k; p[2] += z * k; q[0] -= x * k; q[1] -= y * k; q[2] -= z * k; } } });
  var gens = Object.keys(G.gens).sort(function (a, b) { return G.gens[a][1] - G.gens[b][1]; }), PAS = 74, BAS = -(gens.length * PAS) / 2;
  gens.forEach(function (k, n) { var a = n * 2.1, r = 150 + 30 * (n % 3); P2['g:' + k] = [Math.cos(a) * r, BAS + n * PAS, Math.sin(a) * r]; });
  P2.moi = [0, BAS + gens.length * PAS + 50, 0];
  ids.forEach(function (i) { if (P2[i]) return; var v = V[i].filter(function (x) { return x.vers[0] === 'g'; })[0], p = P1[i]; if (v) { var q = P2[v.vers], l = Math.hypot(q[0], q[2]); P2[i] = [q[0] * (1 + 130 / l) + 50 * (has() - 0.5), q[1] + 60 * (has() - 0.5), q[2] * (1 + 130 / l) + 50 * (has() - 0.5)]; } else P2[i] = [p[0] * 1.9, p[1] * 2.6, p[2] * 1.9]; });

  // les images des étoiles : une petite copie ronde, faite quand l'étoile approche
  // la forme dit la sorte : une idée est ronde, un essai a six côtés, une histoire est une bulle, une personne une arche, un jeu un carré
  function forme(k, e, x, y, z) {
    var f = e.forme, i, a; k.beginPath(); if (f === 'essai') { for (i = 0; i < 6; i++) { a = Math.PI / 3 * i; k[i ? 'lineTo' : 'moveTo'](x + Math.cos(a) * z, y + Math.sin(a) * z); } k.closePath(); }
    else if (f === 'jeu') { var s = z * 0.9, c = z * 0.36; k.moveTo(x - s + c, y - s); k.arcTo(x + s, y - s, x + s, y + s, c); k.arcTo(x + s, y + s, x - s, y + s, c); k.arcTo(x - s, y + s, x - s, y - s, c); k.arcTo(x - s, y - s, x + s, y - s, c); k.closePath(); }
    else if (f === 'histoire') { k.arc(x, y, z, Math.PI, Math.PI / 2 * 5); k.lineTo(x - z, y + z); k.closePath(); }
    else if (f === 'gens') { k.arc(x, y, z, Math.PI, 0); k.lineTo(x + z, y + z * 0.94); k.lineTo(x - z, y + z * 0.94); k.closePath(); }
    else k.arc(x, y, z, 0, 7);
  }
  var images = {}, enVol = 0;
  function image(e) {
    if (images[e.id]) return images[e.id] === 1 ? null : images[e.id];
    if (!e.image && e.sorte !== 'moi' || enVol > 5) return null; images[e.id] = 1; enVol++;
    var i = new Image(); i.onerror = function () { enVol--; }; i.onload = function () { enVol--; var c = document.createElement('canvas'), n = 144, k = c.getContext('2d'), m = Math.min(i.naturalWidth, i.naturalHeight) * (e.sorte === 'gens' ? 1 : 0.86); c.width = c.height = n; forme(k, e, n / 2, n / 2, n / 2); k.clip(); k.drawImage(i, (i.naturalWidth - m) / 2, (i.naturalHeight - m) * 0.45, m, m, 0, 0, n, n); images[e.id] = c; sale = 1; };
    if (e.sorte === 'moi') { var v = ''; try { v = J.dessin && moi ? J.dessin(moi, false, true) : ''; } catch (x) { /* sans dessin */ } if (typeof v !== 'string' || v.indexOf('<svg') !== 0) { enVol--; return null; } if (v.indexOf('xmlns=') < 0) v = v.replace('<svg', '<svg xmlns="http://www.w3.org/2000/svg"'); if (!/^<svg[^>]*\swidth=/.test(v)) v = v.replace('<svg', '<svg width="200" height="200"'); i.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(v); } else i.src = e.image;
    return null;
  }
  var lueurs = {};
  function lueur(c) { if (lueurs[c]) return lueurs[c]; var k = document.createElement('canvas'), x = k.getContext('2d'), r = x.createRadialGradient(64, 64, 0, 64, 64, 64); k.width = k.height = 128; r = x.createRadialGradient(64, 64, 0, 64, 64, 64); r.addColorStop(0, c + 'cc'); r.addColorStop(0.25, c + '55'); r.addColorStop(1, c + '00'); x.fillStyle = r; x.fillRect(0, 0, 128, 128); return lueurs[c] = k; }
  function teinte(e) { return e.sorte === 'moi' ? '#ffffff' : TEINTES[e.dom]; }
  var RAYON = { domaine: 30, jeu: 15, savoir: 9, carte: 12, gens: 19, histoire: 12, defi: 10, experience: 12, note: 12, question: 11, regard: 12, recit: 12, musique: 12, oeuvre: 12, scene: 12, decouverte: 12, objet: 12, moi: 30 };

  // l'œil : il regarde le point « vise », de loin « dist », tourné de « a » et penché de « b »
  var vue = 'tout', melange = 0, melangeBut = 0, oeil = { a: 0.5, b: 0.16, dist: 3000, vise: [0, 0, 0] }, but = { dist: 1750, vise: [0, 0, 0] }, choisi = null, libre = false, trajet = null, pas = 0, sale = 1, t0 = performance.now(), relie = null, cadre = [0, 0];
  function place(i) { var p = P1[i], q = P2[i], m = melange; return m <= 0 ? p : m >= 1 ? q : [p[0] + (q[0] - p[0]) * m, p[1] + (q[1] - p[1]) * m, p[2] + (q[2] - p[2]) * m]; }
  function projeter(p) { var x = p[0] - oeil.vise[0], y = p[1] - oeil.vise[1], z = p[2] - oeil.vise[2], ca = Math.cos(oeil.a), sa = Math.sin(oeil.a), x1 = x * ca - z * sa, z1 = x * sa + z * ca, cb = Math.cos(oeil.b), sb = Math.sin(oeil.b), y2 = y * cb - z1 * sb, z2 = y * sb + z1 * cb, w = oeil.dist - z2; if (w < 40) return null; var f = Math.min(L, H * 1.5) * 1.05 / w; return [L / 2 + cadre[0] + x1 * f, H / 2 + cadre[1] - y2 * f, w, f]; }
  var fondCiel = null;
  function fond() {
    fondCiel = document.createElement('canvas'); fondCiel.width = L; fondCiel.height = H; var k = fondCiel.getContext('2d'), r = k.createLinearGradient(0, 0, L, H); r.addColorStop(0, '#0a0c22'); r.addColorStop(0.5, '#141544'); r.addColorStop(1, '#0c1030'); k.fillStyle = r; k.fillRect(0, 0, L, H);
    [['#5a2f8a', 0.2, 0.3, 0.6], ['#1f5f8a', 0.8, 0.7, 0.7], ['#7a2f5a', 0.7, 0.15, 0.4]].forEach(function (b) { var n = Math.max(L, H) * b[3], q = k.createRadialGradient(b[1] * L, b[2] * H, 0, b[1] * L, b[2] * H, n); q.addColorStop(0, b[0] + '66'); q.addColorStop(1, b[0] + '00'); k.fillStyle = q; k.fillRect(0, 0, L, H); });
    graine = 5; for (var i = 0; i < 260; i++) { k.fillStyle = 'rgba(255,255,255,' + (0.15 + has() * 0.6) + ')'; k.beginPath(); k.arc(has() * L, has() * H, 0.4 + has() * 1.1, 0, 7); k.fill(); }
  }
  function taille() { R = Math.min(2, window.devicePixelRatio || 1); L = innerWidth; H = innerHeight; cv.width = L * R; cv.height = H * R; fond(); cadrer(); sale = 1; }
  // la fiche couvre un bord : le centre du ciel se décale d'autant
  function cadrer() { var f = !$('#fiche').hidden ? $('#fiche') : !$('#menu').hidden ? $('#menu') : null, r = f && f.getBoundingClientRect(); cadreBut = !r ? [0, vue === 'geants' ? 20 : 10] : r.width > L * 0.7 ? [0, -(H - r.top) / 2 + 24] : [-(L - r.left) / 2, 14]; sale = 1; }
  var cadreBut = [0, 0];

  function visible(e) { return vue === 'tout' || e.sorte === 'gens' || e.sorte === 'moi' || choisi && V[choisi].some(function (v) { return v.vers === e.id; }) || e.id === choisi || trajet && trajet.indexOf(e.id) >= 0; }
  var ecran = [];
  function dessiner(t) {
    g.setTransform(R, 0, 0, R, 0, 0); g.globalCompositeOperation = 'source-over'; g.globalAlpha = 1; g.drawImage(fondCiel, 0, 0);
    var naissance = CALME ? 1 : Math.min(1, (t - t0) / 1900), ex = 1 - Math.pow(1 - naissance, 3), Q = {}, proches = {}, surTrajet = {}, i, k; ecran = [];
    ids.forEach(function (i) { var p = place(i); if (ex < 1) p = [p[0] * ex, p[1] * ex, p[2] * ex]; Q[i] = projeter(p); });
    if (choisi) { proches[choisi] = 2; V[choisi].forEach(function (v) { proches[v.vers] = 1; }); }
    if (trajet) for (i = 0; i <= pas; i++) surTrajet[trajet[i]] = 1;
    // les fils
    g.globalCompositeOperation = 'lighter'; g.lineCap = 'round';
    var calme = !choisi && !trajet;      // de loin, pas de pelote : seulement les fils entre deux étoiles que l'enfant connaît, et la chaîne des géants
    X.fils.forEach(function (f, n) {
      if (calme && !f.moi && !f.suite && !(T[f.a].on && T[f.b].on)) return;
      var a = Q[f.a], b = Q[f.b], A = T[f.a], B = T[f.b]; if (!a || !b || !visible(A) || !visible(B)) return; if (Math.max(a[0], b[0]) < -60 || Math.min(a[0], b[0]) > L + 60 || Math.max(a[1], b[1]) < -60 || Math.min(a[1], b[1]) > H + 60) return;
      var mien = choisi && (f.a === choisi || f.b === choisi), etape = trajet ? trajet.indexOf(f.a) : -1, route = trajet && etape >= 0 && (trajet[etape + 1] === f.b || trajet[etape - 1] === f.b), fait = route && surTrajet[f.a] && surTrajet[f.b], loin = Math.min(1, 1500 / (a[2] + b[2])), allume = A.on && B.on;
      var o = route ? (fait ? 1 : 0.55) : trajet ? 0.05 : mien ? 0.85 : choisi ? 0.10 : f.suite ? (vue === 'geants' ? 0.75 : 0.4) : allume ? 0.45 : 0.17; o *= ex * (route || mien ? 1 : Math.max(0.35, loin)); if (o < 0.02) return;
      var c = route ? '#ffd45c' : f.suite ? '#ffd9a0' : f.moi ? '#ffffff' : teinte(B.sorte === 'moi' ? A : B), mx = (a[0] + b[0]) / 2, my = (a[1] + b[1]) / 2, cx = mx + (b[1] - a[1]) * 0.12, cy = my - (b[0] - a[0]) * 0.12;
      g.strokeStyle = c; if (mien || route || f.suite && vue === 'geants') { g.globalAlpha = o * 0.22; g.lineWidth = route ? 13 : 8; g.beginPath(); g.moveTo(a[0], a[1]); g.quadraticCurveTo(cx, cy, b[0], b[1]); g.stroke(); }
      g.globalAlpha = o; g.lineWidth = route ? 4 : mien ? 2.4 : f.suite ? 2 : 1.1; g.beginPath(); g.moveTo(a[0], a[1]); g.quadraticCurveTo(cx, cy, b[0], b[1]); g.stroke();
      if (!CALME && (mien || route || f.suite || allume && n % 2)) {      // un grain de lumière court le long du fil, de l'ancien vers le nouveau
        var sens = f.de ? f.de === f.a : route ? trajet[etape + 1] === f.b : f.b === choisi || !mien, u = (t / (f.suite ? 2600 : 2100) + n * 0.37) % 1; if (!sens) u = 1 - u; var w = 1 - u, px = w * w * a[0] + 2 * w * u * cx + u * u * b[0], py = w * w * a[1] + 2 * w * u * cy + u * u * b[1], z = route || mien ? 9 : 6; g.globalAlpha = Math.min(1, o * 1.5); g.drawImage(lueur(c), px - z, py - z, 2 * z, 2 * z);
      }
    });
    // les étoiles, de la plus lointaine à la plus proche
    var ordre = ids.filter(function (i) { return Q[i] && visible(T[i]); }).sort(function (a, b) { return Q[b][2] - Q[a][2]; }), noms = [];
    ordre.forEach(function (i) {
      var e = T[i], q = Q[i]; if (q[0] < -90 || q[0] > L + 90 || q[1] < -90 || q[1] > H + 90) return;
      var c = teinte(e), r = RAYON[e.sorte] * (vue === 'geants' && e.sorte === 'gens' ? 1.55 : 1), sur = trajet ? surTrajet[i] ? 1 : trajet.indexOf(i) >= 0 ? 0.6 : 0.13 : choisi ? proches[i] ? 1 : 0.2 : 1, z = Math.max(2.2, r * q[3] * ex); if (i === choisi) z = Math.max(z, 34); else if ((proches[i] || surTrajet[i]) && e.sorte !== 'savoir') z = Math.max(z, 17);
      z = Math.min(z, 95); var hz = z * (e.on ? 3.4 : 2.2) * (i === choisi && !CALME ? 1.12 + 0.1 * Math.sin(t / 420) : 1); g.globalCompositeOperation = 'lighter'; g.globalAlpha = sur * (e.on ? 0.95 : 0.42); g.drawImage(lueur(c), q[0] - hz, q[1] - hz, 2 * hz, 2 * hz);
      g.globalCompositeOperation = 'source-over'; var im = z > 11 ? image(e) : null; g.globalAlpha = sur * (e.on || i === choisi || proches[i] || surTrajet[i] || e.sorte === 'gens' || e.sorte === 'domaine' ? 1 : 0.72);
      g.fillStyle = im ? '#1a1f4c' : c; forme(g, e, q[0], q[1], z); g.fill(); if (im) g.drawImage(im, q[0] - z, q[1] - z, 2 * z, 2 * z);
      if (z > 6 && !im) { g.fillStyle = 'rgba(255,255,255,.45)'; g.beginPath(); g.arc(q[0] - z * 0.28, q[1] - z * 0.3, z * 0.32, 0, 7); g.fill(); }
      if (im) { g.strokeStyle = surTrajet[i] ? '#ffd45c' : c; g.lineWidth = Math.max(2, z * 0.09); forme(g, e, q[0], q[1], z); g.stroke(); }
      if (sur > 0.15) ecran.push([i, q[0], q[1], Math.max(z, 13), q[2]]);
      var pr = i === choisi ? 1e6 : i === 'moi' ? 1e5 : surTrajet[i] || trajet && trajet.indexOf(i) >= 0 ? 9e4 : proches[i] ? 5e4 : e.sorte === 'domaine' ? 4e4 : z > (e.sorte === 'gens' ? 15 : 13) ? 1000 : 0; if (pr && ex > 0.7 && (sur > 0.5)) noms.push([pr - q[2], i, q[0], q[1] + z, c, sur]);
    });
    // les noms : les plus importants d'abord, jamais l'un sur l'autre
    g.globalCompositeOperation = 'source-over'; g.textAlign = 'center'; g.textBaseline = 'top'; var boites = [];
    noms.sort(function (a, b) { return b[0] - a[0]; }).slice(0, 46).forEach(function (n) {
      var e = T[n[1]], gros = n[1] === choisi || e.sorte === 'domaine' || e.sorte === 'moi', f = gros ? 18 : 15, x = n[2], y = n[3] + 5; g.font = (gros ? 800 : 600) + ' ' + f + 'px "Baloo 2", sans-serif'; var w = g.measureText(e.nom).width / 2 + 5, ht = f + 3 + (vue === 'geants' && e.quand ? 15 : 0); if (x - w < 0 || x + w > L || y > H - 6) { if (n[1] !== choisi) return; }
      if (boites.some(function (b) { return Math.abs(b[0] - x) < b[2] + w && y < b[1] + b[3] && y + ht > b[1]; })) return; boites.push([x, y, w, ht]); g.globalAlpha = Math.min(1, n[5]); g.lineWidth = 4; g.lineJoin = 'round'; g.strokeStyle = 'rgba(10,12,34,.85)'; g.strokeText(e.nom, x, y); g.fillStyle = '#fff'; g.fillText(e.nom, x, y); if (vue === 'geants' && e.quand) { g.font = '600 14px "Baloo 2", sans-serif'; g.strokeText(e.quand, x, y + f); g.fillStyle = '#ffd9a0'; g.fillText(e.quand, x, y + f); }
    }); g.globalAlpha = 1;
  }

  function vers(v, k) { return CALME ? v : k; }
  var avant = 0, angle = null;
  function image1(t) {
    requestAnimationFrame(image1); if (document.hidden) return; var dt = Math.min(60, t - avant || 16); avant = t; var k = CALME ? 1 : 1 - Math.exp(-dt / 330), j;
    melange += (melangeBut - melange) * k; if (Math.abs(melangeBut - melange) < 0.002) melange = melangeBut;
    var cible = choisi && !libre ? place(choisi) : but.vise; for (j = 0; j < 3; j++) oeil.vise[j] += (cible[j] - oeil.vise[j]) * k; oeil.dist += (but.dist - oeil.dist) * k; for (j = 0; j < 2; j++) cadre[j] += (cadreBut[j] - cadre[j]) * k;
    if (trajet && angle !== null) { var da = Math.atan2(Math.sin(angle - oeil.a), Math.cos(angle - oeil.a)); oeil.a += da * k; if (doigts.length) angle = null; } else if (!CALME && !doigts.length && !libre) oeil.a += dt * (choisi ? 0.00006 : 0.00009);
    if (CALME && !sale) return; sale = 0; dessiner(t);
  }

  // la fiche : ce que c'est, ce qu'on peut en faire, ce à quoi c'est relié
  var parler = window.VOIX.dire;
  function pastille(e) { var i = el('i'); i.style.setProperty('--c', teinte(e)); if (e.image) i.style.backgroundImage = 'url("' + e.image + '")'; return i; }
  function ligne(id, dit) { dit = dit || X.raison(choisi, id); var e = T[id], li = el('li'), b = bouton('', '', function () { trajet = null; aller(id); }), s = el('span'); s.appendChild(el('b', e.nom)); s.appendChild(el('small', dit)); b.appendChild(pastille(e)); b.appendChild(s); li.appendChild(b); return li; }
  function fiche() {
    var z = $('#fiche'), e = T[choisi]; z.textContent = ''; if (!e) { z.hidden = true; cadrer(); return; } z.hidden = false; $('#menu').hidden = true; $('#voyager').setAttribute('aria-expanded', 'false'); z.style.setProperty('--c', teinte(e)); devise();
    var i0 = trajet ? trajet.indexOf(choisi) : -1, lien0 = i0 > 0 ? X.entre(trajet[i0 - 1], choisi) : null, pourquoi = lien0 ? X.raison(trajet[i0 - 1], choisi) : '';
    if (trajet) z.appendChild(el('p', 'Voyage : étape ' + (i0 + 1) + ' sur ' + trajet.length, 'pas'));
    var h = el('div', null, 'tete'), n = el('div'); if (e.image) { var im = el('img'); im.src = e.image; im.alt = ''; h.appendChild(im); } n.appendChild(el('p', e.sorte === 'savoir' ? 'Une idée · ' + niveau(e.niv) : e.sorte === 'gens' ? e.quand : e.film ? 'Un film où tu agis' : e.sorte === 'objet' ? 'Un objet · ' + e.quand : SORTES[e.sorte], 'quoi')); n.appendChild(el('h1', e.nom)); h.appendChild(n); z.appendChild(h);
    var dit = e.dit || (e.sorte === 'domaine' ? V[choisi].length + ' étoiles tournent autour de cette galaxie.' : ''); if (lien0) { z.appendChild(el('p', pourquoi, 'gain')); }
    z.appendChild(el('p', dit));
    if (e.sorte === 'jeu') { var ca = X.cartesDuJeu(choisi.slice(2)).length, pts = joues[choisi.slice(2)]; z.appendChild(el('p', 'On y gagne des points' + (ca ? ', et ' + (ca > 1 ? ca + ' cartes' : 'une carte') + ' de l’album' : '') + '.' + (ca ? prochaine(choisi, pts ? pts.points : 0) : '') + (pts && pts.points ? ' Tu as déjà ' + pts.points + ' point' + (pts.points > 1 ? 's' : '') + ' ici.' : ''), 'gain')); }
    var b = el('div', null, 'boutons'), aDire = e.nom + '. ' + (lien0 ? pourquoi + ' ' : '') + dit + (trajet ? i0 < trajet.length - 1 ? ' Touche « Étape suivante ».' : ' Tu es arrivé !' : ''), voix = bouton('🔊', 'gros haut', function () { parler(aDire); }); voix.setAttribute('aria-label', 'Écouter');
    if (trajet && i0 < trajet.length - 1) { b.appendChild(bouton('Étape suivante', 'gros or', suivant)); b.appendChild(voix); b.appendChild(bouton('Arrêter', 'gros', function () { trajet = null; fiche(); })); }
    else if (trajet) { b.appendChild(bouton('Un autre voyage', 'gros or', function () { trajet = null; choisi = null; menu(true); })); b.appendChild(voix); }
    if (e.lien && (!trajet || i0 === trajet.length - 1)) { var a = el('a', { jeu: 'Jouer', savoir: 'Explorer l’idée', carte: 'Voir la carte', gens: 'Voir sa carte', histoire: 'Lire l’histoire', defi: 'Faire le défi', experience: 'Faire l’expérience', note: 'Fabriquer la note', question: 'Y réfléchir', regard: 'Regarder ainsi', recit: 'Entrer dans l’histoire', musique: 'Entrer dans la musique', oeuvre: 'Entrer dans l’œuvre', scene: 'Entrer en scène', decouverte: 'Refaire la découverte', objet: 'Essayer en 3D', film: 'Voir le film' }[e.film ? 'film' : e.sorte], 'gros' + (trajet ? '' : ' or')); a.href = e.lien; b.insertBefore(a, b.firstChild); }
    if (!trajet) { b.appendChild(voix); b.appendChild(bouton('Relier à…', 'gros', function () { relie = choisi; choisi = null; $('#fiche').hidden = true; but.dist = distance(); cadrer(); devise('Touche une autre étoile : je cherche le chemin.'); })); b.appendChild(bouton('Fermer', 'gros', fermerFiche)); }
    z.appendChild(b);
    if (!trajet) {
      var tr = e.sorte === 'gens' && window.Epaules ? window.Epaules.tour(choisi, T, V, aller, teinte) : null; if (tr) { z.appendChild(el('h2', 'Debout sur leurs épaules')); z.appendChild(tr); aDire += ' ' + tr.dit; }      // la tour : qui a les pieds sur les épaules de qui
      var OL = window.OBJETS_LIENS, objets = OL && e.sorte === 'gens' ? OL.vers(choisi) : []; if (objets.length) { z.appendChild(el('h2', 'À essayer en 3D')); var uo = el('ul', null, 'fils'); objets.forEach(function (x) { var li = el('li'), a = el('a'), im = el('img'), sp = el('span'); a.href = '../cartes/objets.html#' + x[0]; im.src = '../cartes/images/objet-' + x[0] + '.webp'; im.alt = ''; sp.appendChild(el('b', OL.noms.O[x[0]])); sp.appendChild(el('small', x[2])); a.appendChild(im); a.appendChild(sp); li.appendChild(a); uo.appendChild(li); }); z.appendChild(uo); }
      var maitres = V[choisi].filter(function (v) { return v.fil.suite && v.fil.de !== choisi; }), eleves = V[choisi].filter(function (v) { return v.fil.suite && v.fil.de === choisi; }), reste = V[choisi].filter(function (v) { return !v.fil.suite && !(e.sorte === 'gens' && T[v.vers].sorte === 'objet'); });
      [[e.sorte === 'gens' ? 'Il y a eu avant' : '', maitres], ['Et après', eleves], [e.sorte === 'gens' ? 'Ses idées aujourd’hui' : 'Relié à', reste]].forEach(function (x) { if (!x[1].length) return; z.appendChild(el('h2', x[0])); var u = el('ul', null, 'fils'); x[1].forEach(function (v) { u.appendChild(ligne(v.vers, e.sorte === 'domaine' && T[v.vers].dit || X.raison(choisi, v.vers) || v.fil.dit)); }); z.appendChild(u); });
    } else if (lien0 && lien0.source) { var s = el('a', 'D’où on le sait', 'source'); s.href = lien0.source; s.target = '_blank'; s.rel = 'noopener'; z.appendChild(s); }
    z.scrollTop = 0; cadrer(); parler(aDire);
  }
  // la même règle que cartes/dos.js : 10 points, puis 30, puis 60…
  function prochaine(id, p) { var c = X.cartesDuJeu(id.slice(2)).map(function (k) { return T['c:' + k] || T['g:' + k]; }).filter(function (e) { return e && !gagnees[e.carte]; }), n = 0; if (!c.length) return ' Tu les as toutes !'; n = +(album.dons || {})[id.slice(2)] || 0; var m = 5 * (n + 1) * (n + 2) - p; return m > 0 ? ' Encore ' + m + ' point' + (m > 1 ? 's' : '') + ', et tu gagnes « ' + c[0].nom + ' ».' : ' « ' + c[0].nom + ' » t’attend dans l’album !'; }
  function niveau(n) { var r = window.Notions.niveaux.filter(function (x) { return x[0] === n; })[0]; return r ? r[1] : ''; }
  function distance() { var r = L / H; return vue === 'geants' ? (r < 0.8 ? 640 : 900) : r < 0.8 ? 1950 : 2080; }
  function aller(id) { relie = null; if ($('#explorer')) $('#explorer').href = 'index.html' + (id === 'moi' || T[id].sorte === 'domaine' ? '' : '#' + id); if (vue === 'geants' && T[id].sorte !== 'gens' && id !== 'moi' && !trajet) changer('tout', 1); choisi = id; libre = false; but.dist = trajet ? recul() : T[id].sorte === 'domaine' ? 760 : 430; fiche(); sale = 1; try { history.replaceState(null, '', '#' + id); } catch (e) { /* tant pis */ } }
  // en voyage : le fil qu'on suit se met en travers de l'écran, assez loin pour voir l'étoile d'avant et celle d'après
  function recul() { var p = P1[trajet[pas]], o = [trajet[pas - 1], trajet[pas + 1]].filter(Boolean).map(function (i) { return P1[i]; }), q = o[o.length - 1], n = Math.max.apply(null, o.map(function (k) { return Math.hypot(k[0] - p[0], k[1] - p[1], k[2] - p[2]); })); var s = trajet[pas + 1] ? 1 : -1; angle = Math.atan2(-(q[2] - p[2]) * s, (q[0] - p[0]) * s); oeil.b = 0.16; return Math.max(430, Math.min(2600, n * (L < 700 ? 3 : 3.5))); }
  // fermer une fiche ne renvoie pas au centre : on reste là où on regardait
  var ACCUEIL = 'L’univers des savoirs. Touche une étoile pour savoir ce que c’est, ou « Voyager » pour partir.'; window.VOIX.suite(ACCUEIL);
  function fermerFiche() { window.VOIX.taire(); window.VOIX.suite(ACCUEIL); liberer(); trajet = null; choisi = null; $('#fiche').hidden = true; cadrer(); devise(); try { history.replaceState(null, '', location.pathname); } catch (e) { /* tant pis */ } }
  function fermer() { libre = false; trajet = null; if (vue === 'geants' && choisi) but.vise = place(choisi).slice(), but.vise[0] = but.vise[2] = 0; else but.vise = [0, 0, 0]; choisi = null; but.dist = distance(); $('#fiche').hidden = true; cadrer(); devise(); try { history.replaceState(null, '', location.pathname); } catch (e) { /* tant pis */ } }
  function suivant() { if (pas < trajet.length - 1) { pas++; aller(trajet[pas]); } }
  function partir(a, b) { var c = X.chemin(a, b); if (!c.length) return; if (vue !== 'tout') changer('tout', 1); trajet = c; pas = 0; aller(a); }
  function hasard(l) { return l[Math.floor(Math.random() * l.length)]; }
  function surprise() { var l = ids.filter(function (i) { return /^[jcgshfxnpr]:/.test(i); }), a, b, c, n = 0; do { a = hasard(l); b = hasard(l); c = a === b ? [] : X.chemin(a, b); } while ((c.length < 5 || c.length > 10) && ++n < 200); partir(a, b); }
  function menu(o) {
    var z = $('#menu'); z.hidden = !o; $('#voyager').setAttribute('aria-expanded', String(!!o)); if (!o) { cadrer(); return; } choisi = null; trajet = null; $('#fiche').hidden = true; but.dist = distance(); devise(); z.textContent = ''; z.appendChild(el('h1', 'Où va-t-on ?')); z.appendChild(el('p', 'Tout ce que les humains ont appris est relié. Choisis un voyage, et avance d’étoile en étoile.')); var l = el('div', null, 'liste');
    parler('Où va-t-on ? Choisis un voyage, et avance d’étoile en étoile. Le bouton jaune : voyage surprise. Les autres : ' + G.voyages.map(function (v) { return window.Langues && Langues.active ? Langues.t(v[0]) : v[0]; }).join('. ') + '.');
    l.appendChild(bouton('Voyage surprise', 'or', surprise)); G.voyages.forEach(function (v) { l.appendChild(bouton(v[0], '', function () { partir(v[1], v[2]); })); }); z.appendChild(l); cadrer();
  }
  function devise(x) {
    var z = $('#devise'); z.textContent = ''; if (x) { z.textContent = x; z.classList.add('vue'); parler(x); return; }
    if (vue === 'geants' && !choisi && $('#menu').hidden) { z.appendChild(document.createTextNode('« Si j’ai vu plus loin, c’est en montant sur les épaules de géants. »')); z.appendChild(el('small', 'Isaac Newton, dans une lettre à Robert Hooke. L’image vient d’un maître du Moyen Âge, Bernard de Chartres.')); z.classList.add('vue'); setTimeout(function () { if (vue === 'geants' && !relie) z.classList.remove('vue'); }, 9000); } else z.classList.remove('vue');
  }
  function changer(v, seul) { vue = v; melangeBut = v === 'geants' ? 1 : 0; document.querySelectorAll('[data-vue]').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.vue === v)); }); if (seul) return; choisi = null; libre = false; trajet = null; relie = null; $('#fiche').hidden = true; $('#menu').hidden = true; $('#voyager').setAttribute('aria-expanded', 'false'); but.dist = distance(); but.vise = v === 'geants' ? [0, BAS + 120, 0] : [0, 0, 0]; if (v === 'geants') { oeil.b = 0.06; monte = CALME ? 0 : performance.now() + 1500; if (CALME) but.vise = [0, P2.moi[1] - 150, 0]; } else monte = 0; cadrer(); devise(); sale = 1; parler(v === 'geants' ? 'Les géants. « Si j’ai vu plus loin, c’est en montant sur les épaules de géants », écrivait Isaac Newton. Touche un visage.' : ACCUEIL); }
  // dans la tour, on part du plus ancien et on monte, porté par chacun, jusqu'à soi
  var monte = 0; setInterval(function () { if (!monte || vue !== 'geants' || choisi || doigts.length || performance.now() < monte) return; var h = P2.moi[1] - 120; if (but.vise[1] < h) but.vise[1] = Math.min(h, but.vise[1] + 9); else monte = 0; }, 40);

  // les doigts
  var doigts = [], bouge = 0, ecart = 0;
  cv.addEventListener('pointerdown', function (e) { try { cv.setPointerCapture(e.pointerId); } catch (x) { /* tant pis */ } doigts.push({ id: e.pointerId, x: e.clientX, y: e.clientY }); if (doigts.length === 1) bouge = 0; else { bouge = 99; ecart = 0; } monte = 0; });
  // un doigt déplace le ciel ; deux doigts approchent l'endroit pincé, et le font tourner
  cv.addEventListener('pointermove', function (e) {
    var d = doigts.filter(function (x) { return x.id === e.pointerId; })[0]; if (!d) return; var dx = e.clientX - d.x, dy = e.clientY - d.y; d.x = e.clientX; d.y = e.clientY; bouge += Math.abs(dx) + Math.abs(dy); sale = 1;
    if (doigts.length === 2) {
      var u = doigts[0], v = doigts[1], n = Math.hypot(u.x - v.x, u.y - v.y), cap = Math.atan2(v.y - u.y, v.x - u.x); if (ecart) { var tour = Math.atan2(Math.sin(cap - tourne), Math.cos(cap - tourne)); oeil.a -= dx * 0.0025 + tour * 0.8; if (vue !== 'geants') oeil.b = Math.max(-1.2, Math.min(1.2, oeil.b + dy * 0.0025)); zoomer(ecart / n, (u.x + v.x) / 2, (u.y + v.y) / 2, 1); } ecart = n; tourne = cap; return;
    }
    if (doigts.length > 2 || bouge < 7) return;
    if (e.shiftKey || e.buttons === 2) { oeil.a -= dx * 0.006; oeil.b = Math.max(-1.2, Math.min(1.2, oeil.b + dy * 0.005)); return; }
    var f = Math.min(L, H * 1.5) * 1.05 / oeil.dist; deplacer(-dx / f, dy / f);
  });
  var tourne = 0; cv.addEventListener('contextmenu', function (e) { e.preventDefault(); });
  // on quitte l'étoile suivie : le regard devient libre et reste où on le met
  function liberer() { if (!libre) { but.vise = oeil.vise.slice(); libre = true; } angle = null; monte = 0; }
  function bornes(v) { if (vue === 'geants') { v[0] = Math.max(-500, Math.min(500, v[0])); v[2] = Math.max(-500, Math.min(500, v[2])); v[1] = Math.max(BAS, Math.min(P2.moi[1], v[1])); } else { var n = Math.hypot(v[0], v[1], v[2]); if (n > 1500) for (var j = 0; j < 3; j++) v[j] *= 1500 / n; } }
  function decale(v, x, y) { var ca = Math.cos(oeil.a), sa = Math.sin(oeil.a), cb = Math.cos(oeil.b), sb = Math.sin(oeil.b); v[0] += x * ca - y * sa * sb; v[1] += y * cb; v[2] += -x * sa - y * ca * sb; }
  function deplacer(x, y) { liberer(); decale(but.vise, x, y); bornes(but.vise); oeil.vise = but.vise.slice(); sale = 1; }
  function lache(e) { var seul = doigts.length === 1; doigts = doigts.filter(function (x) { return x.id !== e.pointerId; }); ecart = 0; if (e.type === 'pointerup' && seul && bouge < 9) toucher(e.clientX, e.clientY); }
  cv.addEventListener('pointerup', lache); cv.addEventListener('pointercancel', lache);
  // approcher un endroit : l'étoile la plus proche du doigt (ou le point du ciel) reste sous le doigt pendant que tout grandit
  function zoomer(k, x, y, net) {
    var d0 = but.dist; but.dist = Math.max(120, Math.min(3600, d0 * k)); k = but.dist / d0; sale = 1; if (net) oeil.dist = but.dist; if (x === undefined || k === 1) return; liberer();
    var m = null, q = 110, j; if (k < 1) ecran.forEach(function (e) { var n = Math.hypot(e[1] - x, e[2] - y); if (n < q) { q = n; m = e[0]; } });
    if (m) { var p = place(m); for (j = 0; j < 3; j++) but.vise[j] += (p[j] - but.vise[j]) * (1 - k); } else { var f = Math.min(L, H * 1.5) * 1.05 / d0; decale(but.vise, (x - L / 2 - cadre[0]) / f * (1 - k), -(y - H / 2 - cadre[1]) / f * (1 - k)); }
    bornes(but.vise); if (net) oeil.vise = but.vise.slice();
  }
  $('#plus').addEventListener('click', function () { zoomer(0.6); }); $('#moins').addEventListener('click', function () { zoomer(1.7); }); $('#entier').addEventListener('click', function () { if (vue === 'geants') changer('geants'); else { fermer(); oeil.b = 0.16; } }); $('#chezmoi').addEventListener('click', function () { if (!$('#menu').hidden) menu(false); trajet = null; aller('moi'); });
  cv.addEventListener('wheel', function (e) { e.preventDefault(); zoomer(Math.exp(Math.max(-120, Math.min(120, e.deltaY)) * 0.002), e.clientX, e.clientY); }, { passive: false });
  function toucher(x, y) {
    var m = null, q = 1e9; ecran.forEach(function (e) { var d = Math.hypot(e[1] - x, e[2] - y) - e[3]; if (d < 20 && d + e[4] * 0.004 < q) { q = d + e[4] * 0.004; m = e[0]; } });
    if (!m) { if (!$('#menu').hidden) menu(false); else if (choisi && !trajet) fermerFiche(); else if (relie) { relie = null; devise(); } return; }
    if (relie && m !== relie) { var a = relie; relie = null; if (m === 'moi') { aller(m); return; } partir(a === 'moi' ? hasard(V.moi).vers : a, m); return; } if (trajet && trajet.indexOf(m) < 0) trajet = null; else if (trajet) pas = Math.max(pas, trajet.indexOf(m)); aller(m);
  }
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape') { if (!$('#menu').hidden) menu(false); else fermer(); } else if (e.target === document.body && e.key === 'ArrowLeft') { oeil.a -= 0.15; sale = 1; } else if (e.target === document.body && e.key === 'ArrowRight') { oeil.a += 0.15; sale = 1; } });
  document.querySelectorAll('[data-vue]').forEach(function (b) { b.addEventListener('click', function () { changer(b.dataset.vue); }); }); $('#voyager').addEventListener('click', function () { menu($('#menu').hidden); });
  document.addEventListener('joueur', function () { location.reload(); });
  window.addEventListener('resize', taille); if (document.fonts && document.fonts.ready) document.fonts.ready.then(function () { sale = 1; });
  taille(); oeil.dist = CALME ? distance() : 4200; but.dist = distance(); var h0 = decodeURIComponent(location.hash.slice(1));
  if (h0 === 'geants') changer('geants'); else if (T[h0]) setTimeout(function () { aller(h0); }, CALME ? 0 : 1500);
  window.Ciel = { oeil: oeil, P1: P1, reseau: X, aller: aller, partir: partir, surprise: surprise, suivant: suivant, etat: function () { return { vue: vue, choisi: choisi, trajet: trajet, pas: pas, ecran: ecran, allumees: allumees }; } };
  requestAnimationFrame(image1);
})();
