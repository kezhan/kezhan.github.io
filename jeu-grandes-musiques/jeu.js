/* Les grandes musiques : l'accueil, puis pour chaque musique sept façons d'y entrer : écouter, suivre, séparer les voix, diriger, changer, jouer, et l'histoire derrière.
 * Notes et voix : morceaux.js. Calculs : moteur.js. Son : son.js. Dessins : scenes.js. Textes : textes.js. Voisins : toile.js.
 * Gardé sur l'appareil : musiques-v1 { faits: { id: 1, 'id-clavier': 1 } } (joueurs.js en fait des points) ; musiques-v1-journal { muet, vus: { id: { ecouter: 1… } }, sent: { id: 'joie' } }.
 * id : écoutée en entier, et trois autres façons d'y entrer menées au bout. id-clavier : l'air joué de mémoire. Tout est ouvert. Aucun ressenti n'est faux. */
(function () {
  'use strict';
  var L = window.Morceaux.L, un = window.Morceaux.un, G = window.Moteur, X = window.Scenes, S = window.Son, TX = window.TextesMusiques, T = TX.T, W = window.GrandesMusiques, J = window.Joueurs, CLE = 'musiques-v1', JOURNAL = 'musiques-v1-journal';
  var graine = /[?&]graine=(\d+)/.exec(location.search), g0 = graine ? +graine[1] : 0, $ = function (s) { return document.querySelector(s); }, calme = false;
  function alea() { if (!graine) return Math.random(); g0 = (g0 * 16807 + 11) % 2147483647; return g0 / 2147483647; }
  try { var mq = matchMedia('(prefers-reduced-motion: reduce)'); calme = mq.matches; mq.addEventListener('change', function () { calme = mq.matches; }); } catch (e) { /* vieux navigateur */ }
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* sans mémoire */ } }
  var ACTES = [['ecouter', 'Écouter'], ['suivre', 'Suivre'], ['voix', 'Les voix'], ['chef', 'Le chef'], ['changer', 'Changer'], ['clavier', 'Jouer'], ['derriere', 'Histoire']], COMPTENT = ['suivre', 'voix', 'chef', 'changer', 'clavier'];
  var memo = { faits: {} }, lu = lire(CLE).faits || {}, lj = lire(JOURNAL), carnet = { muet: lj.muet === true, vus: {}, sent: {} };
  L.forEach(function (m) { [m.id, m.id + '-clavier'].forEach(function (i) { if (lu[i] === 1) memo.faits[i] = 1; }); var q = lj.vus && lj.vus[m.id], s = lj.sent && lj.sent[m.id]; carnet.vus[m.id] = {}; ACTES.forEach(function (a) { if (q && q[a[0]] === 1) carnet.vus[m.id][a[0]] = 1; }); if (TX.ECHO.hasOwnProperty(s)) carnet.sent[m.id] = s; }); S.muet = carnet.muet;
  function insec(t) { return String(t).replace(/ ([?!:;»%…])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/— /g, '—\u00a0'); }
  function el(b, cl, t) { var x = document.createElement(b); if (cl) x.className = cl; if (t !== undefined) x.textContent = insec(t); return x; }
  function bouton(t, cl, f, id) { var b = el('button', 'gros ' + (cl || ''), t); b.type = 'button'; b.onclick = f; if (id) b.id = id; return b; }
  function niveau() { try { return J && J.difficulte ? J.difficulte() : null; } catch (e) { return null; } }
  function court() { var n = niveau(); return n === null || n === undefined || n <= 6; }
  function long(t) { return Array.isArray(t) ? t[court() ? 0 : 1] : t; }
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(alea() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }
  function svg(d) { return '<svg viewBox="0 0 24 24" aria-hidden="true">' + d + '</svg>'; }
  var ICONES = { ecouter: '<path d="M4 14v-2a8 8 0 0 1 16 0v2"/><path d="M4 13h3v6H5.500A1.500 1.500 0 0 1 4 17.500zM20 13h-3v6h1.500a1.500 1.500 0 0 0 1.500-1.500z" fill="currentColor"/>', suivre: '<path d="M3 16c3-9 5-9 8-3s5 5 9-6"/><circle cx="20" cy="7" r="2" fill="currentColor"/>', voix: '<path d="M4 6h16M4 12h11M4 18h7"/><circle cx="19" cy="12" r="1.800" fill="currentColor"/><circle cx="15" cy="18" r="1.800" fill="currentColor"/>', chef: '<path d="M5 20l9-9"/><circle cx="4.800" cy="20" r="1.800" fill="currentColor"/><path d="M14 5c2-2 5-1 5 1.500S16 11 18 12"/>', changer: '<path d="M7 17V5l11-2v11"/><circle cx="4.800" cy="17.500" r="2.500" fill="currentColor"/><path d="M15.500 21l2.500-3 2.500 3M18 18v4" stroke-width="1.800"/>', clavier: '<path d="M3 5h18v14H3zM9 5v14M15 5v14"/><path d="M7.800 5h2.400v7H7.800zM13.800 5h2.400v7h-2.400z" fill="currentColor"/>', derriere: '<path d="M12 6C9 4 6 4 3 5v14c3-1 6-1 9 1 3-2 6-2 9-1V5c-3-1-6-1-9 1zM12 6v14"/>' };

  /* ---------- la voix, l'adresse, les écrans ---------- */
  var x = null, acte = '', ici = '', dernier = '', chrono = 0, place = 0, minuteurs = [];
  function plusTard(f, ms) { var t = setTimeout(f, ms); minuteurs.push(t); return t; }
  function dit(t, tait) { $('#bulle').textContent = insec(t); dernier = t; if (!tait) S.dire(t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); document.body.classList.toggle('muet', S.muet); } boutonSon();
  $('#son').onclick = function () { S.couper(!S.muet); carnet.muet = S.muet; garder(JOURNAL, carnet); boutonSon(); };
  function adresse(h) { try { history.replaceState(null, '', location.pathname + location.search + (h ? '#' + h : '')); } catch (e) { /* sans adresse */ } }
  function ecran(nom, titre, ton) { minuteurs.forEach(clearTimeout); minuteurs = []; S.stop(); S.taire(); ici = nom; document.body.className = 'e-' + nom + (S.muet ? ' muet' : ''); document.body.dataset.ecran = nom; $('#accueil').hidden = nom !== 'accueil'; $('#morceau').hidden = nom !== 'morceau'; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; $('#titre b').textContent = insec(titre); document.body.style.setProperty('--ton', ton || '#2b2458'); }
  function fait(a) { var v = carnet.vus[x.id]; v[a] = 1; garder(JOURNAL, carnet); onglets(); if (v.ecouter && COMPTENT.filter(function (k) { return v[k]; }).length >= 3 && !memo.faits[x.id]) { memo.faits[x.id] = 1; garder(CLE, memo); S.bruit('oui'); } }

  /* ---------- l'accueil ---------- */
  function conseil() { var n = niveau(), l = L.filter(function (m) { return !memo.faits[m.id]; }); if (n === null || n === undefined) n = 4; return l.filter(function (m) { return m.niv <= n; }).sort(function (a, b) { return b.niv - a.niv; })[0] || l[0] || null; }
  // à quoi sert une musique ? trois réponses ; la première du groupe est son image
  var GROUPES = [
    { id: 'danser', nom: 'Danser, rire', coul: '#d9542c', de: ['agbadza', 'cafard', 'feuille'], dit: 'Le pied tape tout seul. On danse, on rit, on est ensemble.' },
    { id: 'apprendre', nom: 'Apprendre', coul: '#2f7fd1', de: ['prelude', 'geetham', 'etoiles'], dit: 'Trois musiques écrites pour des élèves. Elles sont belles quand même !' },
    { id: 'coeur', nom: 'Dire son cœur', coul: '#c23a68', de: ['aloha', 'jasmin', 'lamma', 'larmes'], dit: 'Aimer, pleurer, dire au revoir : la musique le dit, même sans les mots.' }
  ];
  // la petite carte de l'entrée (../univers/grande-carte.js) : les groupes d'abord, puis deux à quatre musiques à la fois ; « tout » les montre ensemble
  var vue = '', carte = null;
  function groupe(id) { return GROUPES.filter(function (g) { return g.id === id; })[0]; }
  function entree(A, c) {
    var z = el('div', 'entree'); A.appendChild(z); A.appendChild(bouton('Toutes les musiques', '', function () { accueil(false, 'tout'); }, 'tout-voir'));
    carte = window.GrandeCarte(z, { forme: 'etoile', coeurs: [{ nom: '10 musiques', html: imageDe('jasmin'), coul: '#6a4bc0' }], coeur: function () { accueil(false, 'tout'); }, toucher: function (id) { accueil(false, id); }, branches: GROUPES.map(function (g) { return { id: g.id, nom: g.nom, html: imageDe(g.de[0]), coul: g.coul, ici: !!c && g.de.indexOf(c.id) >= 0, part: g.de.filter(function (i) { return memo.faits[i]; }).length / g.de.length }; }) });
  }
  function imageDe(id) { return '<img src="vignettes/' + id + '.webp" alt="" draggable="false">'; }
  function accueil(de, v) {
    if (v !== undefined) vue = v; if (carte) { carte.fin(); carte = null; } var gr = groupe(vue);
    ecran('accueil', gr ? gr.nom : 'Les grandes musiques'); document.body.classList.toggle('carte', !vue); $('#maison').hidden = !vue; $('#retour').hidden = !!vue; x = null; acte = ''; adresse(vue); var ceux = L.filter(function (m) { return !gr || gr.de.indexOf(m.id) >= 0; }), n = ceux.filter(function (m) { return memo.faits[m.id]; }).length, c = conseil(), A = $('#accueil'), t = gr ? gr.dit : !vue ? 'À quoi sert une musique ? Choisis !' : !c ? 'Tu es entré dans toutes les musiques ! Laquelle veux-tu réentendre ?' : n ? 'Te revoilà ! Dans quelle musique entres-tu ?' : 'Touche une musique : tu vas entrer dedans !'; A.innerHTML = '';
    var h = el('div', 'bas'), p = el('p'), mot = el('p', '', t); mot.id = 'mot'; p.id = 'compte'; p.setAttribute('role', 'img'); p.setAttribute('aria-label', n + ' musiques sur ' + ceux.length); p.innerHTML = '<span style="width:' + 100 * n / ceux.length + '%"></span><b>' + n + ' / ' + ceux.length + '</b>'; h.appendChild(mot); h.appendChild(p); A.appendChild(h); if (!vue) entree(A, c); else {
    var z = el('div', 'disques'); W.L.filter(function (w) { return !gr || gr.de.indexOf(w.id) >= 0; }).forEach(function (w) { var m = un(w.id), b = el('button', 'disque' + (m === c ? ' ici' : '')), k = el('canvas'), q = carnet.vus[m.id], pts = el('span', 'points'); b.type = 'button'; b.dataset.va = m.id; b.style.setProperty('--f', m.ton); k.width = 360; k.height = 240; b.appendChild(k); b.appendChild(el('b', '', m.nom)); b.appendChild(el('small', '', m.qui + ', ' + m.ou)); ACTES.forEach(function (a) { pts.appendChild(el('i', q[a[0]] ? 'vu' : '')); }); b.appendChild(pts); if (memo.faits[m.id]) { var e = el('span', 'etoile' + (memo.faits[m.id + '-clavier'] ? ' or' : '')); e.innerHTML = svg('<path d="M12 2l3 6.600 7 .8-5.200 4.900L18.300 21 12 17.500 5.700 21l1.500-6.700L2 9.400l7-.8z"/>'); b.appendChild(e); b.setAttribute('aria-label', m.nom + ', déjà visitée'); } b.onclick = function () { place = window.scrollY; ouvrir(m.id); }; z.appendChild(b); vignette(k, m); }); if (gr) z.classList.add('peu'); A.appendChild(z); }
    window.scrollTo(0, de === true ? place : 0); dernier = t; if (de !== 'muet') S.dire(t);
  }
  function vignette(k, m, l, h) { var c = k.getContext('2d'); if (l) { k.width = l; k.height = h; } c.save(); X[m.id](c, k.width, k.height, etat(m, G.lire(m), m.theme.a + 5, true)); c.restore(); }
  function remonter() { if (ici === 'accueil') accueil(false, ''); else accueil(true); }
  $('#maison').onclick = remonter;

  /* ---------- la scène : le décor, le fil de la mélodie, les notes de chaque voix ---------- */
  var toile = $('#toile'), ctx = toile.getContext('2d'), Wc = 1, Hc = 1, image = 0, V = null, t0 = performance.now(), avantImage = 0;
  // V : ce qu'il y a à voir. { P: la partition lue, pos: fonction ou nombre, joue, cache, perles, choisie, muets, baton }
  function etat(m, P, pos, immobile) {
    var E = { t: immobile || calme ? 2.2 : (performance.now() - t0) / 1000, v: {}, force: G.force(m, pos) * (V && V.fo ? V.fo() : 1), calme: calme || !!immobile, pas: pos, joue: !!immobile || !!(V && V.joue), muets: V && V.muets }, sp = G.pas(m, pos); E.force = Math.max(0, Math.min(1, E.force));
    P.voix.forEach(function (v) { var l = 0, h = v.ev.length, z; while (l < h) { z = (l + h) >> 1; if (v.ev[z].t <= pos) l = z + 1; else h = z; } var e = v.ev[l - 1]; if (V && V.muets && V.muets[v.id]) e = null; var q = e ? e.n[e.n.length - 1] : 60; E.v[v.id] = e && E.joue ? { e: Math.max(0, 1 - (pos - e.t) * sp / Math.max(0.45, Math.min(1.1, e.d * sp))), m: typeof q === 'number' ? q : 60, n: l } : { e: 0, m: typeof q === 'number' ? q : 60, n: V && V.depart ? 0 : l }; }); return E;
  }
  function taille() { var r = toile.parentNode.getBoundingClientRect(), d = Math.min(2, window.devicePixelRatio || 1); Wc = Math.max(1, r.width); Hc = Math.max(1, r.height); if (toile.width !== Math.round(Wc * d) || toile.height !== Math.round(Hc * d)) { toile.width = Math.round(Wc * d); toile.height = Math.round(Hc * d); } ctx.setTransform(d, 0, 0, d, 0, 0); }
  function bornes(P) { var a = 200, b = 0; P.voix.forEach(function (v) { v.ev.forEach(function (e) { e.n.forEach(function (n) { if (typeof n === 'number') { a = Math.min(a, n); b = Math.max(b, n); } }); }); }); return [a, b]; }
  function peindre() {
    if (!x || !V) return; taille(); var m = x, P = V.P, pos = typeof V.pos === 'function' ? V.pos() : V.pos || 0, E = etat(m, P, pos); if (V.coups) E.coups = V.coups; E.present = V.present; ctx.clearRect(0, 0, Wc, Hc); ctx.save(); X[m.id](ctx, Wc, Hc, E); ctx.restore();
    if (V.perles) perles(); else if (!V.cache && !m.rythme) rouleau(m, P, pos, E); if (V.baton) baton();
  }
  function lisse(c, l) { c.beginPath(); l.forEach(function (p, i) { if (!i) c.moveTo(p[0], p[1]); else { var q = l[i - 1], mx = (p[0] + q[0]) / 2; c.bezierCurveTo(mx, q[1], mx, p[1], p[0], p[1]); } }); c.stroke(); }
  function voile(c, a, b, f) { var g = c.createLinearGradient(0, a, 0, b), k = 'rgba(8,8,30,'; g.addColorStop(0, k + '0)'); g.addColorStop(0.16, k + f + ')'); g.addColorStop(0.84, k + f + ')'); g.addColorStop(1, k + '0)'); c.fillStyle = g; c.fillRect(0, a, Wc, b - a); }
  function rouleau(m, P, pos, E) {
    var c = ctx, b = V.bornes || (V.bornes = bornes(P)), haut = Hc * 0.2, bas = Hc * 0.8, larg = Wc < 520 ? 36 : 52, p0 = calme ? Math.floor(pos / larg) * larg : pos - larg * 0.3, k = Wc / larg, TON = X.TONS[m.id], fil = [], perc = 0;
    function X0(t) { return (t - p0) * k; } function Y(n) { return bas - (n - b[0]) / Math.max(1, b[1] - b[0]) * (bas - haut); }
    voile(c, haut - 26, bas + 26, 0.34); c.lineCap = 'round';
    P.voix.forEach(function (v, i) {
      var muet = V.muets && V.muets[v.id], mel = v.id === m.theme.voix, y0; if (muet && V.absente) return; c.globalAlpha = muet ? 0.14 : 1; if (typeof (v.ev[0] || { n: [0] }).n[0] !== 'number') { y0 = bas + 8 - perc * 7; perc++; }
      v.ev.forEach(function (e) { var xa = X0(e.t), xb = X0(e.t + e.d); if (xb < -8 || xa > Wc + 60) return; var la = V.joue && pos >= e.t && pos < e.t + e.d, passe = e.t <= pos, r = (mel ? 5.5 : 3.4) * (0.75 + 0.5 * G.force(m, e.t)); e.n.forEach(function (n, j) { var y = y0 !== undefined ? y0 : Y(n); if (mel && j === e.n.length - 1) fil.push([xa, y, passe]); if (la) { c.fillStyle = 'rgba(255,255,255,.28)'; c.beginPath(); c.arc(xa + 2, y, r * 2.3, 0, 7); c.fill(); } c.strokeStyle = TON[i]; c.globalAlpha = muet ? 0.14 : la ? 1 : passe ? 0.72 : 0.5; c.lineWidth = la ? r * 2 : r * 1.5; c.beginPath(); c.moveTo(xa + 2, y); c.lineTo(y0 !== undefined ? xa + 3 : Math.max(xa + 3, xb - r * 1.6), y); c.stroke(); }); });
    }); c.globalAlpha = V.muets && V.muets[m.theme.voix] ? 0 : 0.85; c.strokeStyle = '#fff1b8'; c.lineWidth = 2; if (fil.length > 1) lisse(c, fil); c.globalAlpha = 1; var xn = X0(pos); c.strokeStyle = 'rgba(255,255,255,.55)'; c.lineWidth = 2; c.beginPath(); c.moveTo(xn, haut - 12); c.lineTo(xn, bas + 14); c.stroke();
  }
  // les perles de l'air : où elles sont sur la scène
  function lieux(l) { var n = l.length, a = Math.min.apply(null, l.map(function (e) { return G.haut(e); })), b = Math.max.apply(null, l.map(function (e) { return G.haut(e); })), de = l[0].t, fin = l[n - 1].t, q = x.rythme, R0 = Math.min(Wc * 0.4, Hc * 0.37); return l.map(function (e) { if (q) { var an = e.t / 12 * Math.PI * 2 - Math.PI / 2; return [Wc / 2 + Math.cos(an) * R0, Hc * 0.44 + Math.sin(an) * R0]; } return [34 + (Wc - 68) * (e.t - de) / Math.max(1, fin - de), Hc * 0.74 - (G.haut(e) - a) / Math.max(1, b - a) * Hc * 0.44]; }); }
  function perles() {
    var c = ctx, l = V.perles, P = lieux(l), n = V.la || 0, i, r = Math.max(7, Math.min(13, Wc / l.length / 2.3)); if (!x.rythme) { voile(c, Hc * 0.16, Hc * 0.88, 0.42); c.lineWidth = 3; c.strokeStyle = 'rgba(255,241,184,.4)'; lisse(c, P); if (n > 1) { c.lineWidth = 6; c.strokeStyle = '#ffd76a'; lisse(c, P.slice(0, n)); } }
    if (V.avant) { c.setLineDash([3, 6]); c.lineWidth = 2; c.strokeStyle = 'rgba(255,255,255,.6)'; lisse(c, V.avant.map(function (e, i) { var a = Math.min.apply(null, l.map(G.haut)), b = Math.max.apply(null, l.map(G.haut)); return [P[i][0], Hc * 0.74 - (G.haut(e) - a) / Math.max(1, b - a) * Hc * 0.44]; })); c.setLineDash([]); }
    for (i = 0; i < l.length; i++) { var vu = i < n, ch = i === V.choisie || (V.suivante && i === n); c.fillStyle = vu || i === V.choisie ? '#ffd76a' : '#f4efff'; c.strokeStyle = '#2a1c40'; c.lineWidth = 2; if (ch) { c.save(); c.fillStyle = 'rgba(255,215,106,.35)'; c.beginPath(); c.arc(P[i][0], P[i][1], r * (calme ? 2.2 : 2 + 0.35 * Math.sin(performance.now() / 260)), 0, 7); c.fill(); c.restore(); } c.beginPath(); c.arc(P[i][0], P[i][1], ch ? r * 1.25 : r, 0, 7); c.fill(); c.stroke(); }
  }
  function baton() { var c = ctx, b = V.baton, px = b.x * Wc, py = (1 - b.y) * Hc, r = 14 + 22 * b.y; c.strokeStyle = 'rgba(255,255,255,.3)'; c.lineWidth = 2; c.setLineDash([4, 8]); c.beginPath(); c.moveTo(Wc / 2, 0); c.lineTo(Wc / 2, Hc); c.moveTo(0, Hc / 2); c.lineTo(Wc, Hc / 2); c.stroke(); c.setLineDash([]); if (b.but) { var z = { fort: [0, 0, Wc, Hc * 0.4], doux: [0, Hc * 0.6, Wc, Hc * 0.4], vite: [Wc * 0.6, 0, Wc * 0.4, Hc], lent: [0, 0, Wc * 0.4, Hc] }[b.but]; c.fillStyle = b.bien ? 'rgba(140,240,170,.3)' : 'rgba(255,215,106,.26)'; c.fillRect(z[0], z[1], z[2], z[3]); } c.font = '800 15px "Baloo 2", system-ui, sans-serif'; c.textAlign = 'center'; [['Fort', Wc / 2, 18], ['Doux', Wc / 2, Hc - 8], ['Lent', 26, Hc / 2 + 5], ['Vite', Wc - 26, Hc / 2 + 5]].forEach(function (q) { c.lineWidth = 4; c.strokeStyle = 'rgba(10,8,30,.75)'; c.strokeText(q[0], q[1], q[2]); c.fillStyle = '#fff'; c.fillText(q[0], q[1], q[2]); }); var g = c.createRadialGradient(px, py, 0, px, py, r * 2); g.addColorStop(0, 'rgba(255,240,180,.95)'); g.addColorStop(0.4, 'rgba(255,215,106,.6)'); g.addColorStop(1, 'rgba(255,215,106,0)'); c.fillStyle = g; c.beginPath(); c.arc(px, py, r * 2, 0, 7); c.fill(); }
  function tourne(t) { requestAnimationFrame(tourne); if (document.hidden || ici !== 'morceau' || !V || acte === 'derriere') return; if (t - avantImage < (V.joue || !calme ? 30 : 160)) return; avantImage = t; peindre(); }
  requestAnimationFrame(tourne);

  /* ---------- une musique ---------- */
  function ouvrir(id, a) { x = un(id); if (!x) return accueil(); S.preparer(G.lire(x)); aller(a || 'ecouter'); }
  function onglets() {
    var n = $('#onglets'), v = carnet.vus[x.id], apres = ACTES.filter(function (a) { return !v[a[0]] && a[0] !== acte; })[0]; n.innerHTML = '';
    ACTES.forEach(function (a) { var b = el('button', (a[0] === acte ? 'la ' : '') + (v[a[0]] ? 'vu ' : '') + (v[acte] && a === apres ? 'suite' : '')); b.type = 'button'; b.dataset.acte = a[0]; b.innerHTML = svg(ICONES[a[0]]) + '<span>' + a[1] + '</span>'; b.setAttribute('aria-label', a[1] + (v[a[0]] ? ', fait' : '')); if (a[0] === acte) b.setAttribute('aria-current', 'page'); b.onclick = function () { aller(a[0]); }; n.appendChild(b); });
  }
  function aller(a) {
    ecran('morceau', x.nom, x.ton); acte = a; document.body.dataset.acte = a; adresse(x.id + (a === 'ecouter' ? '' : '/' + a)); onglets(); V = { P: G.lire(x), pos: x.theme.a, depart: true }; mains(null); $('#livre').hidden = a !== 'derriere'; $('#scene').hidden = $('#cote').hidden = a === 'derriere'; $('#outils').innerHTML = ''; $('#outils').className = ''; $('#scene').className = ''; $('#scene').setAttribute('aria-label', x.nom); S.auDepart = function () { if (x && acte === a) { minuteurs.forEach(clearTimeout); A[a](); } }; A[a]();
  }
  function outils(l, cl) { var o = $('#outils'); o.innerHTML = ''; o.className = cl || ''; l.forEach(function (b) { o.appendChild(b); }); return o; }
  function viser(id) { var b = document.getElementById(id); if (b) b.focus({ preventScroll: true }); }
  function joue(P, o) { S.taire(); o = o || {}; var f = o.fini; V.P = P; V.joue = true; V.depart = false; V.bornes = null; V.pos = S.ou; V.muets = o.muets; V.fo = o.force ? function () { return o.force(); } : null; o.fini = function () { V.joue = false; V.pos = o.a === undefined ? P.fin - 1 : o.a - 1; if (f) f(); }; S.joue(P, x, o); if (o.reste === undefined) o.reste = 0.6; }
  function apres() { var v = carnet.vus[x.id], n = ACTES.filter(function (a) { return !v[a[0]]; })[0]; return n ? bouton(n[0] === 'derriere' ? 'L’histoire derrière' : n[0] === 'clavier' ? 'La jouer au clavier' : n[0] === 'chef' ? 'Devenir le chef' : n[0] === 'voix' ? 'Séparer les voix' : n[0] === 'changer' ? 'La changer' : n[0] === 'suivre' ? 'La suivre du doigt' : 'L’écouter', 'un', function () { aller(n[0]); }, 'apres') : bouton('Une autre musique', 'un', function () { accueil(true); }, 'apres'); }
  // le doigt sur la scène : une seule façon de l'écouter à la fois
  var surScene = null; function mains(f) { surScene = f; $('#scene').classList.toggle('doigt', !!f); }
  function point(ev) { var r = toile.getBoundingClientRect(); return [(ev.clientX - r.left), (ev.clientY - r.top)]; }
  var tenu = false; $('#scene').addEventListener('pointerdown', function (ev) { if (surScene) { tenu = true; surScene(point(ev), 'pose'); } }); window.addEventListener('pointermove', function (ev) { if (tenu && surScene) surScene(point(ev), 'glisse'); }); ['pointerup', 'pointercancel'].forEach(function (n) { window.addEventListener(n, function () { tenu = false; }); });

  var A = {};
  /* ---------- écouter : l'air, puis toute la musique, la main levée quand il revient ---------- */
  A.ecouter = function () {
    var t = T[x.id], P = G.lire(x); mains(null); V = { P: P, pos: 0, depart: true }; dit(long(t.avant)); outils([bouton('Écouter l’air', 'un', air, 'air'), bouton('Toute la musique', '', tout, 'tout')]);
    function air() { dit(x.rythme ? 'Voici la cloche. Retiens-la !' : 'Voici l’air. Retiens-le !', true); outils([bouton('Toute la musique', '', tout, 'tout')]); joue(P, { de: x.theme.a, a: x.theme.b, muets: x.rythme ? { hochet: 1, kagan: 1, mains: 1 } : null, fini: function () { V.muets = null; dit('Quand ' + t.lever + ', touche la grande main !'); outils([bouton('Toute la musique', 'un', tout, 'tout'), bouton('Encore l’air', '', air, 'air')]); } }); }
    function tout() {
      var touches = [], r = { justes: 0, trop: 0, sur: x.retours.length }, b = bouton('Je l’entends !', 'main', lever, 'main'); b.insertAdjacentHTML('afterbegin', svg('<path d="M7 12V6.500a1.500 1.500 0 0 1 3 0V11V4.500a1.500 1.500 0 0 1 3 0V11V5.500a1.500 1.500 0 0 1 3 0V12V8.500a1.500 1.500 0 0 1 3 0V15a6 6 0 0 1-6 6h-1.500a5 5 0 0 1-4.300-2.400L4 14.500c-.8-1.500 1-2.700 2-1.500z"/>')); outils([b, bouton('Arrêter', '', function () { A.ecouter(); }, 'arret')]); dit('Écoute… Quand ' + t.lever + ', touche la main.', true); b.focus({ preventScroll: true });
      function lever() { var p = S.ou(), q; if ((x.aussi || []).some(function (a) { return p >= a - 2 && p <= a + 16; })) { dit('Presque ! Cela lui ressemble beaucoup.', true); return; } touches.push(p); q = G.mains(x, x.retours, touches); if (q.justes > r.justes) { dit('Oui ! C’est lui !', true); b.classList.add('bien'); plusTard(function () { b.classList.remove('bien'); }, 900); } else dit(p < 24 ? 'C’est le tout début. Attends qu’il revienne.' : 'Pas maintenant… écoute bien.', true); r = q; }
      joue(P, { fini: function () { fait('ecouter'); ressenti(r); } });
    }
    function ressenti(r) { var l = r.justes === r.sur ? 'Tu l’as entendu à chaque fois. Quelle oreille !' : r.justes ? 'Tu l’as entendu ' + r.justes + ' fois sur ' + r.sur + '.' : 'Il est revenu ' + (r.sur > 1 ? r.sur + ' fois' : 'une fois') + ', bien caché. Tu pourras réessayer.'; dit(l + ' Et toi, qu’as-tu ressenti ?'); outils(TX.CE.map(function (c) { var b = bouton(c[1], 'coeur', function () { carnet.sent[x.id] = c[0]; garder(JOURNAL, carnet); dit(TX.ECHO[c[0]]); outils([apres(), bouton('Réécouter', '', tout, 'tout')]); viser('apres'); }); b.style.setProperty('--c', c[2]); b.dataset.coeur = c[0]; return b; }), 'coeurs'); }
  };

  /* ---------- suivre : le doigt passe de perle en perle ---------- */
  function lAir(o) { return G.bout(o.ev, x.theme.a, x.theme.b); }
  A.suivre = function () {
    var t = T[x.id], P = G.lire(x), v = G.voix(x, x.theme.voix), l = lAir(v), n = 0; V = { P: P, pos: x.theme.a, perles: l, la: 0, suivante: true }; dit('Passe le doigt sur les perles, dans l’ordre.'); outils([bouton('Note suivante', 'un', un1, 'suivante')]); viser('suivante'); mains(doigt);
    function un1() { if (n >= l.length) return; var e = l[n]; n++; V.la = n; e.n.forEach(function (h) { S.note(v.timbre, h, Math.min(0.9, e.d * G.pas(x, e.t)), 0.6); }); if (n === l.length) { mains(null); plusTard(question, 700); outils([]); } }
    function doigt(p) { var q = lieux(l), k = 0; while (n < l.length && k++ < 4 && Math.hypot(p[0] - q[n][0], p[1] - q[n][1]) < 40) { un1(); if (n < l.length && Math.hypot(q[n][0] - q[n - 1][0], q[n][1] - q[n - 1][1]) > 30) break; } }
    function question() { var d = t.dessin; dit(d.q); outils(melange([0, 1, 2]).map(function (i) { var b = bouton(d.o[i], 'choix', function () { if (i) { S.bruit('non'); b.disabled = true; b.classList.add('barre'); dit('Regarde encore le dessin.'); return; } S.bruit('oui'); fait('suivre'); V.la = l.length; dit(long(d.dit)); outils([apres(), bouton('L’écouter', '', rejoue, 'rejoue'), bouton('Recommencer', '', A.suivre, 'encore')]); viser('apres'); }); b.dataset.juste = i ? 0 : 1; return b; }), 'liste'); }
    function rejoue() { V.la = 0; V.suivante = false; joue(P, { de: x.theme.a, a: x.theme.b, muets: autres(), fini: function () { V.la = l.length; } }); (function suit() { if (acte !== 'suivre' || !V.joue) return; var p = S.ou(); V.la = l.filter(function (e) { return e.t <= p; }).length; plusTard(suit, 40); })(); }
  };
  function autres() { var o = {}; x.voix.forEach(function (v) { if (v.id !== x.theme.voix) o[v.id] = 1; }); return o; }

  /* ---------- les voix : enlever, remettre, puis deviner ---------- */
  A.voix = function () {
    var t = T[x.id].voix, P = G.lire(x), TON = X.TONS[x.id], muets = {}, vues = {}, tours = 0, b0; V = { P: P, pos: x.boucle[0], depart: true }; mains(null); dit('Enlève une voix, écoute, puis remets-la. Que manque-t-il ?'); boutons();
    function boutons() { outils(x.voix.map(function (v, i) { var b = bouton(v.nom, 'piste', function () { muets[v.id] = muets[v.id] ? 0 : 1; vues[v.id] = 1; if (S.vif()) S.voix(v.id, !muets[v.id]); else boucle(); V.muets = muets; b.setAttribute('aria-pressed', !muets[v.id]); dit(t[v.id]); jeu(); }); b.dataset.v = v.id; b.style.setProperty('--c', TON[i]); b.setAttribute('aria-pressed', !muets[v.id]); return b; }).concat([b0 = bouton('Écouter la boucle', 'un', function () { if (S.vif()) { S.stop(); V.joue = false; b0.textContent = 'Écouter la boucle'; } else boucle(); }, 'boucle')]), 'pistes' + (x.voix.length % 2 ? ' impair' : '')); }
    function boucle() { if (b0) b0.textContent = 'Arrêter'; joue(P, { de: x.boucle[0], a: x.boucle[1], muets: muets, reste: 0, fini: boucle }); }
    function jeu() { if (Object.keys(vues).length >= 2 && !document.getElementById('devine')) $('#outils').appendChild(bouton('La devinette', 'un', function () { tours = 0; devine(); }, 'devine')); }
    function devine() {
      S.stop(); var i = Math.floor(alea() * x.voix.length), m = {}, c = x.voix[i]; m[c.id] = 1; dit('Une voix est partie. Laquelle ?'); ecoute();
      function ecoute() { joue(P, { de: x.boucle[0], a: x.boucle[1], muets: m, fini: ecoute, reste: 0 }); V.cache = !S.muet; V.absente = true; V.present = x.rythme && !S.muet ? {} : null; if (V.cache) V.muets = null; else if (x.rythme) { V.present = {}; V.present[c.id] = false; } }
      outils(x.voix.map(function (v, k) { var b = bouton(v.nom, 'piste', function () { if (k !== i) { S.bruit('non'); b.disabled = true; b.classList.add('barre'); dit('Non : ' + bas(v.nom) + ', on l’entend encore.', true); return; } S.stop(); S.bruit('oui'); V.cache = V.absente = false; V.present = null; V.joue = false; V.muets = null; tours++; if (tours < 2) { dit('Oui ! ' + t[v.id]); outils([bouton('Encore une', 'un', devine, 'devine'), bouton('Revenir aux voix', '', A.voix, 'revenir')]); viser('devine'); } else { fait('voix'); dit('Deux fois juste ! Tu sais écouter dans l’épaisseur.'); outils([apres(), bouton('Encore une', '', devine, 'devine')]); viser('apres'); } }); b.dataset.juste = k === i ? 1 : 0; b.style.setProperty('--c', TON[k]); return b; }), 'pistes');
    }
  };
  function bas(t) { return t.charAt(0).toLowerCase() + t.slice(1); }

  /* ---------- le chef : la main fait la force et la vitesse ---------- */
  A.chef = function () {
    var t = T[x.id].chef, P = G.lire(x), b = V = { P: P, pos: Math.max(0, t[0][0] - 12), depart: true, baton: { x: 0.5, y: 0.5 } }, k = -1, ok = 0, temps = 0, bien = 0, avant = 0; b = V.baton; dit('Pose le doigt sur l’image. En haut, c’est fort ; à droite, c’est vite !'); outils([bouton('À toi, chef !', 'un', partir, 'partir')]); mains(bouge);
    function bouge(p) { b.x = Math.max(0, Math.min(1, p[0] / Wc)); b.y = Math.max(0, Math.min(1, 1 - p[1] / Hc)); }
    function cran(nom, dx, dy, id) { return bouton(nom, 'cran', function () { b.x = Math.max(0.05, Math.min(0.95, b.x + dx)); b.y = Math.max(0.05, Math.min(0.95, b.y + dy)); }, id); }
    function y() { return !b.but ? false : b.but === 'fort' ? b.y > 0.6 : b.but === 'doux' ? b.y < 0.4 : b.but === 'vite' ? b.x > 0.6 : b.x < 0.4; }
    function partir() {
      ok = 0; k = -1; outils([cran('Plus fort', 0, 0.3, 'fort'), cran('Plus doux', 0, -0.3, 'doux'), cran('Plus lent', -0.3, 0, 'lent'), cran('Plus vite', 0.3, 0, 'vite')], 'crans'); dit('Fais ce que tu veux… et guette la demande.', true); avant = performance.now(); var de = Math.max(0, t[0][0] - 12);
      joue(P, { de: de, a: t[2][1], force: function () { return 0.35 + 1.05 * b.y; }, vite: function () { return b.x < 0.5 ? 0.62 + 0.76 * b.x : 0.52 + 0.96 * b.x; }, fini: finir }); suit();
    }
    function suit() {
      if (acte !== 'chef' || !V.joue) return; var p = S.ou(), n = performance.now(), dt = n - avant; avant = n; var i = -1; t.forEach(function (q, j) { if (p >= q[0] && p < q[1]) i = j; }); if (i !== k) { bilan(); k = i; temps = bien = 0; b.but = i < 0 ? '' : t[i][2]; if (i >= 0) { b.x = b.x > 0.6 || b.x < 0.4 ? 0.5 : b.x; b.y = b.y > 0.6 || b.y < 0.4 ? 0.5 : b.y; dit(t[i][3], true); S.dire(t[i][3]); } } if (i >= 0) { temps += dt; b.bien = y(); if (b.bien) bien += dt; } plusTard(suit, 50);
    }
    function bilan() { if (k >= 0 && temps && bien / temps >= 0.4) { ok++; b.bien = false; } b.but = ''; }
    function finir() { bilan(); if (ok >= 2) { fait('chef'); S.bruit('oui'); dit(ok === 3 ? 'Trois demandes, trois fois juste ! L’orchestre te suit des yeux.' : 'Deux demandes sur trois : l’orchestre te suit !'); outils([apres(), bouton('Diriger encore', '', A.chef, 'encore')]); viser('apres'); } else { dit('Tu as dirigé à ta façon ! Pour les demandes, va dans la partie qui s’allume.'); outils([bouton('Diriger encore', 'un', A.chef, 'encore'), bouton('Autre chose', '', function () { aller('changer'); }, 'autre')]); viser('encore'); } }
  };

  /* ---------- changer : une note, la couleur, la forme ---------- */
  A.changer = function () { (x.rythme ? cloche : air)(); };
  function air() {
    var t = T[x.id], m = x, c = m.changer, o = { teinte: false, forme: false, notes: {} }, v = G.voix(x, c.voix), l = lAir(v), i = 0, moi = false, eux = false; V = { P: G.lire(x), pos: x.theme.a, perles: l, choisie: 0 }; mains(function (p) { var q = lieux(V.perles), k = 0; q.forEach(function (z, j) { if (Math.abs(z[0] - p[0]) < Math.abs(q[k][0] - p[0])) k = j; }); if (k !== i || !tenu) choisir(k); }); dit('Choisis une note, et monte-la ou descends-la. Puis écoute !');
    var bt = bouton(t.teinte[0], 'bascule', function () { o.teinte = !o.teinte; bt.setAttribute('aria-pressed', o.teinte); dit(o.teinte ? long(t.teinte[1]) : 'La couleur d’origine est revenue.'); montre(); }, 'teinte'), bf = c.forme && bouton(t.forme[0], 'bascule', function () { o.forme = !o.forme; bf.setAttribute('aria-pressed', o.forme); dit(o.forme ? long(t.forme[1]) : 'La forme d’origine est revenue.'); }, 'forme'); [bt, bf].forEach(function (b) { if (b) b.setAttribute('aria-pressed', false); });
    outils([bouton('◀', 'petit', function () { choisir(i - 1); }, 'avant'), bouton('Monter', '', function () { bouge(1); }, 'monter'), bouton('Descendre', '', function () { bouge(-1); }, 'descendre'), bouton('▶', 'petit', function () { choisir(i + 1); }, 'apresnote'), bt].concat(bf ? [bf] : []).concat([bouton('Écouter la mienne', 'un', mienne, 'mienne'), bouton('L’originale', '', originale, 'originale')]), 'atelier'); $('#avant').setAttribute('aria-label', 'Note d’avant'); $('#apresnote').setAttribute('aria-label', 'Note d’après');
    function change() { return o.teinte || o.forme || Object.keys(o.notes).some(function (k) { return o.notes[k]; }); }
    function montre() { var n = l.map(function (e) { return { t: e.t, i: e.i, d: e.d, n: e.n.map(function (h) { return (o.teinte ? G.teinter(h, c.base, c.table) : h) + (o.notes[e.i] || 0); }) }; }); V.perles = n; V.avant = change() ? l : null; }
    function choisir(k) { if (V.joue) return; i = (k + l.length) % l.length; V.choisie = i; sonne(); } function sonne() { S.note(v.timbre, G.haut(V.perles[i]), 0.5, 0.6); }
    function bouge(d) { if (V.joue) { S.stop(); V.joue = false; } var e = l[i], n = (o.notes[e.i] || 0) + d; if (Math.abs(n) > 7) { dit('C’est la limite pour cette note.'); return; } o.notes[e.i] = n; montre(); sonne(); dit(n ? 'Cette note a ' + (n > 0 ? 'monté' : 'descendu') + ' de ' + Math.abs(n) + (Math.abs(n) > 1 ? ' petits pas.' : ' petit pas.') : 'Elle est revenue à sa place.', true); }
    function rejoue(P, f) { var q = V.perles, a = V.avant; joue(P, { de: x.theme.a, a: x.theme.b, fini: function () { V.choisie = i; f(); } }); V.perles = q; V.avant = a; V.choisie = -1; }
    function mienne() { if (!change()) { dit('Change d’abord quelque chose : une note, ou la couleur.'); return; } rejoue(G.transformer(x, o), function () { moi = true; bilan('Voilà ta musique ! Écoute l’originale pour comparer.'); }); }
    function originale() { var q = V.perles; V.perles = l; rejoue(G.lire(x), function () { eux = true; V.perles = q; montre(); bilan('Voilà l’originale. Et la tienne ?'); }); }
    function bilan(s) { if (moi && eux) { fait('changer'); if (!document.getElementById('apres')) $('#outils').appendChild(apres()); dit('Tu as entendu les deux. Une seule petite chose change, et tout change !'); } else dit(s); }
  }
  function cloche() {
    var o = G.voix(x, 'cloche').ev.slice(0, 7).map(function (e) { return e.t; }), k = {}, moi = false, eux = false, bs = []; o.forEach(function (i) { k[i] = 1; }); V = { P: G.lire(x), pos: 0, coups: k }; mains(null); dit('Allume ou éteins les coups de la cloche. Puis écoute ta danse !'); var l = []; for (var i = 0; i < 12; i++) (function (i) { var b = bouton(String(i + 1), 'coup', function () { k[i] = k[i] ? 0 : 1; b.setAttribute('aria-pressed', !!k[i]); S.note('coup', 'aigu', 0.3, 0.5); }); b.dataset.i = i; b.setAttribute('aria-label', 'Petit temps ' + (i + 1)); b.setAttribute('aria-pressed', !!k[i]); l.push(b); bs.push(b); })(i);
    outils(l.concat([bouton('Écouter la mienne', 'un', function () { va(k, function () { moi = change(); bilan(moi ? 'Voilà ta cloche. Écoute celle des Éwés pour comparer.' : 'Change d’abord un coup, pour voir !'); }); }, 'mienne'), bouton('L’originale', '', function () { var z = {}; o.forEach(function (i) { z[i] = 1; }); va(z, function () { eux = true; V.coups = k; bilan('Voilà la vraie cloche. Et la tienne ?'); }); }, 'originale')]), 'roue');
    function change() { for (var i = 0; i < 12; i++) if (!!k[i] !== o.indexOf(i) >= 0) return true; return false; }
    function va(z, f) { var c = []; for (var q = 0; q < 36; q++) if (z[q % 12]) c.push({ t: q, d: 1, n: ['aigu'], i: c.length }); var P = { fin: 36, voix: G.lire(x).voix.map(function (v) { return { id: v.id, nom: v.nom, timbre: v.timbre, vol: v.vol, ev: v.id === 'cloche' ? c : G.bout(v.ev, 72, 108).map(function (e, i) { return { t: e.t - 72, d: e.d, n: e.n, i: i }; }) }; }) }; joue(P, { fini: f }); V.coups = z; }
    function bilan(s) { if (moi && eux) { fait('changer'); if (!document.getElementById('apres')) $('#outils').appendChild(apres()); dit('Tu as entendu les deux. Un coup déplacé, et les pieds ne savent plus où aller !'); } else dit(s); }
  }

  /* ---------- le clavier : avec les lumières, puis de mémoire ---------- */
  function touches(l) { var a = Math.min.apply(null, l.map(G.haut)), b = Math.max.apply(null, l.map(G.haut)), N = { 1: 1, 3: 1, 6: 1, 8: 1, 10: 1 }; if (N[a % 12]) a--; if (N[b % 12]) b++; for (var bl = [], no = [], m = a; m <= b; m++) if (N[m % 12]) no.push([m, bl.length]); else bl.push(m); while (bl.length < 5) { b++; if (N[b % 12]) no.push([b, bl.length]); else bl.push(b); } return { bl: bl, no: no }; }
  A.clavier = function () { (x.rythme ? tape : clavier)(); };
  function clavier() {
    var v = G.voix(x, x.clavier.voix), l = G.bout(v.ev, x.clavier.a, x.clavier.b), n = 0, faux = 0, ratees = 0, coeur = false, K = touches(l), C = el('div', 'touches'), par = {}; V = { P: G.lire(x), pos: x.clavier.a, perles: l, la: 0, suivante: true }; mains(null); C.style.setProperty('--n', K.bl.length);
    K.bl.forEach(function (m) { C.appendChild(touche(m, 'blanche')); }); K.no.forEach(function (q) { var b = touche(q[0], 'noire'); b.style.setProperty('--i', q[1]); C.appendChild(b); }); function touche(m, cl) { var b = el('button', cl); b.type = 'button'; b.dataset.m = m; b.setAttribute('aria-label', G.nom(m)); b.appendChild(el('span', '', cl === 'blanche' ? G.nom(m) : '')); b.onpointerdown = function (ev) { ev.preventDefault(); appuie(m); b.focus({ preventScroll: true }); }; b.onkeydown = function (ev) { if ((ev.key === 'Enter' || ev.key === ' ') && !ev.repeat) { ev.preventDefault(); appuie(m); } }; b.onclick = function (ev) { if (ev.detail === 0 && !ev.pointerType) appuie(m); }; par[m] = b; return b; }
    outils([C, bouton('Écouter', '', function () { joue(G.lire(x), { de: x.clavier.a, a: x.clavier.b, muets: autres(), fini: function () { V.perles = l; allume(); } }); V.perles = l; }, 'modele')], 'clavier'); dit('Touche la touche qui brille. Tu joues l’air !'); allume();
    function allume() { Object.keys(par).forEach(function (m) { par[m].classList.toggle('brille', n < l.length && G.haut(l[n]) === +m && (!coeur || ratees >= 2)); }); V.la = n; V.suivante = !coeur; }
    function appuie(m) {
      if (V.joue) { S.stop(); V.joue = false; V.perles = l; } if (n >= l.length) return; S.note(v.timbre, m, 0.55, 0.65); var b = par[m]; b.classList.add('bas'); setTimeout(function () { b.classList.remove('bas'); }, 140); if (m !== G.haut(l[n])) { if (coeur) { faux++; ratees++; dit(ratees >= 2 ? 'Je te la montre.' : m < G.haut(l[n]) ? 'Plus haut !' : 'Plus bas !', true); } else dit('Cherche celle qui brille.', true); allume(); return; }
      n++; ratees = 0; allume(); if (n < l.length) return; if (!coeur) { coeur = true; plusTard(function () { n = 0; faux = 0; allume(); dit('Bravo ! Maintenant, sans lumière. Le dessin t’aide encore.'); }, 900); return; }
      if (faux <= 2) { memo.faits[x.id + '-clavier'] = 1; garder(CLE, memo); } fait('clavier'); plusTard(function () { S.bruit('oui'); dit(faux <= 2 ? 'Tu l’as jouée de mémoire. C’est ta musique, maintenant !' : 'Tu es allé jusqu’au bout sans lumière ! Recommence quand tu veux : ce sera plus facile.'); outils([apres(), bouton('Rejouer', '', clavier, 'encore')]); viser('apres'); }, 600);
    }
  }
  // la cloche se joue en mesure, sur les mains qui frappent
  function tape() {
    var o = G.voix(x, 'cloche').ev.slice(0, 7).map(function (e) { return e.t; }), l = [], P, b; V = { P: G.lire(x), pos: 0 }; mains(null); dit('Écoute deux tours de cloche : long, long, court, long, long, long, court. Ensuite, c’est toi la cloche !'); outils([bouton('C’est parti !', 'un', va, 'partir')]); viser('partir');
    function va() {
      l = []; var c = []; [0, 12].forEach(function (d) { o.forEach(function (i) { c.push({ t: d + i, d: 1, n: ['aigu'], i: c.length }); }); }); var ma = []; for (var q = 0; q < 60; q += 3) ma.push({ t: q, d: 3, n: ['mains'], i: q / 3 }); P = { fin: 60, voix: [{ id: 'cloche', nom: 'La cloche', timbre: 'coup', vol: 0.65, ev: c }, { id: 'mains', nom: 'Les mains', timbre: 'coup', vol: 0.5, ev: ma }] };
      b = bouton('Ding !', 'main', function () { }, 'ding'); function ding() { var p = S.ou(); if (!V.joue) return; S.note('coup', 'aigu', 0.3, 0.6); if (p > 22.5) l.push(p); } b.onpointerdown = function (ev) { ev.preventDefault(); ding(); }; b.onkeydown = function (ev) { if ((ev.key === 'Enter' || ev.key === ' ') && !ev.repeat) { ev.preventDefault(); ding(); } }; outils([b]); dit('Écoute la cloche…'); b.focus({ preventScroll: true }); joue(P, { vite: function () { return 0.72; }, fini: bilan }); plusTard(function att() { if (!V.joue || acte !== 'clavier') return; if (S.ou() >= 22) dit('À toi ! Fais sonner la cloche.', true); else plusTard(att, 60); }, 60);
    }
    function bilan() { var r = compter(l, o), bien = r.justes >= 15 && r.trop <= 6; if (bien) { memo.faits[x.id + '-clavier'] = 1; garder(CLE, memo); } if (r.justes >= 9) { fait('clavier'); S.bruit('oui'); } dit(r.justes + ' coups justes sur ' + r.sur + '. ' + (bien ? 'Le cercle peut danser !' : r.justes >= 9 ? 'Tu tiens la roue ! Encore un essai pour la polir ?' : 'La roue va vite. Dis « long, long, court » tout haut, et réessaie.')); outils([bien ? apres() : bouton('Encore', 'un', va, 'partir'), bien ? bouton('Encore', '', va, 'partir') : apres()]); viser(bien ? 'apres' : 'partir'); }
  }
  function compter(l, o) { var but = [], pris = {}, j = 0; [24, 36, 48].forEach(function (d) { o.forEach(function (i) { but.push(d + i); }); }); l.forEach(function (p) { var k = -1, e = 0.95; but.forEach(function (b, i) { if (!pris[i] && Math.abs(b - p) < e) { e = Math.abs(b - p); k = i; } }); if (k >= 0) { pris[k] = 1; j++; } }); return { justes: j, trop: l.length - j, sur: but.length }; }

  /* ---------- l'histoire derrière, la théorie, la maison, la toile ---------- */
  A.derriere = function () {
    var t = T[x.id], Z = $('#livre'), C = el('div', 'papier'), prem; Z.innerHTML = ''; Z.appendChild(C); Z.scrollTop = 0; window.scrollTo(0, 0); C.appendChild(el('p', 'fiche', (x.autre ? x.autre + '. ' : '') + x.qui.charAt(0).toUpperCase() + x.qui.slice(1) + ', ' + x.ou + ', ' + x.quand + '.'));
    function carte(q, cl, tampon) { var s = el('section', 'fond ' + (cl || '')), d = long(q.d), b = el('button', 'lire'); s.appendChild(b); s.appendChild(el('h2', '', q.t)); if (tampon) s.appendChild(el('p', 'tampon', tampon)); s.appendChild(el('p', '', d)); b.type = 'button'; b.innerHTML = svg('<path d="M4 9.500h3.500L12 5.500v13l-4.500-4H4z" fill="currentColor"/><path d="M15.500 9a4 4 0 0 1 0 6M18 6.500a7.600 7.600 0 0 1 0 11"/>'); b.setAttribute('aria-label', 'Écouter : ' + q.t); b.onclick = function () { dernier = q.t + '. ' + d; S.dire(dernier); }; if (q.va) { var a = el('a', 'vers', q.nom); a.href = q.va; s.appendChild(a); } C.appendChild(s); return q.t + '. ' + (tampon ? tampon + '. ' : '') + d; }
    t.histoire.forEach(function (q) { var s = carte(q, q.sorte || '', q.sorte === 'legende' ? 'Une légende' : q.sorte === 'discute' ? 'On en discute encore' : ''); prem = prem || s; }); carte(t.science, 'science', 'Pourquoi ça fait cet effet'); carte(t.maison, 'maison', 'À vivre à la maison');
    var d = el('section', 'voisins'); d.appendChild(el('h2', '', 'Dans la grande toile')); W.voisins(x.id).forEach(function (k) { var m = un(k[0]); if (m) voisin(d, '#' + m.id, m, m.nom, k[1]); }); voisin(d, '../univers/#m:' + x.id, null, 'Son étoile', 'Tout ce qui touche cette musique, dans la carte du ciel.'); C.appendChild(d); C.appendChild(el('p', 'credit', 'Tous les sons sont fabriqués par l’ordinateur : ce ne sont pas de vrais instruments. ' + TX.ARR[x.id])); C.appendChild(bouton('Une autre musique', 'un', function () { accueil(true); }, 'autre')); fait('derriere'); dernier = prem; S.dire(prem);
  };
  function voisin(z, href, m, nom, pourquoi) { var a = el('a', 'voisin'), k = el('canvas'), t = el('span'); a.href = href; if (m) { vignette(k, m, 120, 90); a.appendChild(k); } else { var c = el('span', 'ciel'); c.innerHTML = '<svg viewBox="0 0 100 100" aria-hidden="true"><path d="M50 50L22 30M50 50L80 34M50 50L46 82" stroke="#8f9ae0" stroke-width="5"/><circle cx="50" cy="50" r="13" fill="#ffd45c"/><circle cx="22" cy="30" r="8" fill="#fff"/><circle cx="80" cy="34" r="8" fill="#fff"/><circle cx="46" cy="82" r="8" fill="#fff"/></svg>'; a.appendChild(c); } t.appendChild(el('b', '', nom)); t.appendChild(document.createTextNode(insec(pourquoi))); a.appendChild(t); z.appendChild(a); }

  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && (ici !== 'accueil' || vue)) remonter(); });
  function route() { var h = location.hash.slice(1).split('/'); if (un(h[0])) ouvrir(h[0], ACTES.some(function (a) { return a[0] === h[1]; }) ? h[1] : ''); else accueil(false, h[0] === 'tout' || groupe(h[0]) ? h[0] : ''); }
  window.addEventListener('hashchange', route);
  window.MusiquesJeu = { GROUPES: GROUPES, ouvrir: ouvrir, aller: aller, accueil: accueil, conseil: conseil, compter: compter, touches: touches, vignette: vignette, lieux: function () { return V.perles ? lieux(V.perles) : null; }, etat: function () { return { id: x && x.id, acte: acte, ecran: ici, vue: vue, joue: !!(V && V.joue), vif: S.vif(), pos: S.vif() ? S.ou() : 0, but: V && V.baton ? V.baton.but : '', la: V && V.la, faits: Object.keys(memo.faits), vus: x ? Object.keys(carnet.vus[x.id]) : [], sent: carnet.sent, dernier: dernier, court: court() }; } };
  route();
})();
