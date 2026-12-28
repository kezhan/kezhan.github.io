/* Le plateau, commun à toutes les découvertes : la voix et les phrases, les boutons, la toile (dessin, doigts, clavier), la mémoire, l'histoire vraie. Il vient de jeu-scene/plateau.js.
 * Une découverte s'ajoute ainsi : Plateau.A.terre = { actes: [['enigme', 'L’énigme'], …], enigme: fonction, essai: fonction, vignette: fonction(g, W, H) }. L'acte « derriere » est ajouté tout seul.
 * Gardé sur l'appareil : decouvertes-v1 { faits: { id: 1 } } (joueurs.js en fait des points) ; decouvertes-v1-journal { muet, vus: { id: { acte: 1 } }, paris: { id: choix }, avis: { id: choix }, mesures: { id: [[réglages, résultat], …] } }. */
(function (R) {
  'use strict';
  var C = R.Corps, S = R.Son, TX = R.TextesDecouvertes, W = R.ToileDecouvertes, J = R.Joueurs, CLE = 'decouvertes-v1', JOURNAL = 'decouvertes-v1-journal', $ = function (s) { return document.querySelector(s); }, A = {}, K = { A: A, S: S, $: $, T: TX.T };
  var graine = /[?&]graine=(\d+)/.exec(location.search), g0 = graine ? (+graine[1] * 7919 + 104729) * 48271 % 2147483647 : 0, calme = false;
  K.alea = function () { if (!graine) return Math.random(); g0 = (g0 * 16807 + 11) % 2147483647; return g0 / 2147483647; }; K.melange = function (l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(K.alea() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; };
  try { var mq = matchMedia('(prefers-reduced-motion: reduce)'); calme = mq.matches; mq.addEventListener('change', function () { calme = mq.matches; }); } catch (e) { /* vieux navigateur */ } K.calme = function () { return calme; };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* sans mémoire */ } }
  var memo = K.memo = { faits: {} }, carnet = K.carnet = { muet: false, vus: {}, paris: {}, avis: {}, mesures: {} };
  K.memoire = function () {
    var lu = lire(CLE).faits || {}, j = lire(JOURNAL); carnet.muet = j.muet === true; S.muet = carnet.muet;
    W.L.forEach(function (m) { var i = m.id, q = j.vus && j.vus[i], t = TX.T[i], z = j.mesures && j.mesures[i]; if (lu[i] === 1) memo.faits[i] = 1; carnet.vus[i] = {}; K.actes(i).forEach(function (a) { if (q && q[a[0]] === 1) carnet.vus[i][a[0]] = 1; }); if (!t) return; ['paris', 'avis'].forEach(function (k) { var c = j[k] && j[k][i]; if (typeof c === 'string' && Object.prototype.hasOwnProperty.call(t.paris, c)) carnet[k][i] = c; }); if (Array.isArray(z)) carnet.mesures[i] = z.filter(function (l) { return Array.isArray(l) && l.length === 2 && l.every(function (x) { return typeof x === 'string' && x.length < 90; }); }).slice(-6); }); boutonSon();
  };
  K.garde = function () { garder(JOURNAL, carnet); };
  function insec(t) { return String(t).replace(/ ([?!:;»%…])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/— /g, '—\u00a0'); } K.insec = insec;
  function el(b, cl, t) { var x = document.createElement(b); if (cl) x.className = cl; if (t !== undefined) x.textContent = insec(t); return x; } K.el = el;
  K.bouton = function (t, cl, f, id) { var b = el('button', 'gros ' + (cl || ''), t); b.type = 'button'; b.onclick = f; if (id) b.id = id; return b; };
  function niveau() { try { return J && J.difficulte ? J.difficulte() : null; } catch (e) { return null; } } K.niveau = niveau;
  K.court = function () { var n = niveau(); return n === null || n === undefined || n <= 6; }; K.long = function (t) { return Array.isArray(t) ? t[K.court() ? 0 : 1] || t[0] : t; };
  function svg(d) { return '<svg viewBox="0 0 24 24" aria-hidden="true">' + d + '</svg>'; } K.svg = svg;
  K.icone = function (d, nom, f, id) { var b = K.bouton('', 'petit', f, id); b.innerHTML = svg(d); b.setAttribute('aria-label', nom); return b; };
  var ICONES = { enigme: '<path d="M9 9a3.200 3.200 0 1 1 4.500 3c-1 .6-1.500 1.200-1.500 2.500M12 18.500h.01"/>', essai: '<path d="M10 3h4M11 3v6l-5.500 9.500a1.500 1.500 0 0 0 1.300 2.300h10.400a1.500 1.500 0 0 0 1.300-2.300L13 9V3M8 15h8"/>', derriere: '<path d="M12 6C9 4 6 4 3 5v14c3-1 6-1 9 1 3-2 6-2 9-1V5c-3-1-6-1-9 1zM12 6v14"/>' };

  /* ---------- la voix, l'adresse, les écrans ---------- */
  var minuteurs = [], ici = '', x = null, acte = '', dernier = '', images = {}; K.etape = ''; K.E = null;
  K.id = function () { return x; }; K.acte = function () { return acte; }; K.ecranIci = function () { return ici; };
  K.plusTard = function (f, ms) { var t = setTimeout(f, ms / S.vitesse); minuteurs.push(t); return t; }; K.annule = function (t) { clearTimeout(t); };
  K.dit = function (t, tait, comment) { t = K.long(t); $('#bulle').textContent = insec(t); dernier = [t, comment]; if (!tait) S.dire(t, comment); }; K.retiens = function (t, c) { dernier = [t, c]; };
  $('#redire').onclick = function () { if (dernier) S.dire(dernier[0], dernier[1]); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); }
  $('#son').onclick = function () { S.couper(!S.muet); carnet.muet = S.muet; K.garde(); boutonSon(); };
  K.adresse = function (h) { try { history.replaceState(null, '', location.pathname + location.search + (h ? '#' + h : '')); } catch (e) { /* sans adresse */ } };
  var TONS = { ciel: '#f2bd52', force: '#f08a5c', vie: '#8fce6a', carnet: '#f2bd52' };
  K.ecran = function (nom, titre, salle) { minuteurs.forEach(clearTimeout); minuteurs = []; S.taire(); S.silence(); S.stop(); S.auDepart = null; ici = nom; document.body.className = 'e-' + nom; document.body.dataset.ecran = nom; $('#accueil').hidden = nom !== 'accueil'; $('#jouer').hidden = nom !== 'jouer'; $('#carnet').hidden = nom !== 'carnet'; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; $('#titre b').textContent = insec(titre); document.body.style.setProperty('--ton', TONS[salle] || TONS.ciel); };
  K.TONS = TONS;
  K.image = function (src, f) { var q = images[src]; if (!q) { q = images[src] = { im: new Image(), l: [], fini: false }; q.im.onload = q.im.onerror = function () { q.fini = true; V.sale = true; q.l.forEach(function (g) { g(q.im); }); q.l = []; }; q.im.src = src; } if (f) { if (q.fini) f(q.im); else q.l.push(f); } return q.fini && q.im.naturalWidth ? q.im : null; };
  K.actes = function (id) { return A[id].seul ? A[id].actes : A[id].actes.concat([['derriere', 'L’histoire']]); };
  K.fait = function (a) { var v = carnet.vus[x]; v[a || acte] = 1; K.garde(); onglets(); if (!memo.faits[x] && A[x].actes.every(function (q) { return v[q[0]]; })) { memo.faits[x] = 1; garder(CLE, memo); } };
  function onglets() { var n = $('#onglets'), l = K.actes(x), v = carnet.vus[x], s = l.filter(function (a) { return !v[a[0]]; })[0]; n.innerHTML = ''; n.className = l.length > 2 ? 'nombreux' : ''; n.hidden = l.length < 2; l.forEach(function (a) { var b = el('button', (a[0] === acte ? 'la' : '') + (v[a[0]] ? ' vu' : '') + (s && s[0] === a[0] && a[0] !== acte && v[acte] ? ' suite' : '')); b.type = 'button'; b.innerHTML = svg(ICONES[a[0]] || ICONES.essai); b.appendChild(el('span', '', a[1])); b.setAttribute('aria-label', a[1] + (v[a[0]] ? ', déjà fait' : '')); if (a[0] === acte) b.setAttribute('aria-current', 'true'); b.dataset.acte = a[0]; b.onclick = function () { K.aller(a[0]); }; n.appendChild(b); }); }
  K.outils = function (l, cl) { var o = $('#outils'); o.innerHTML = ''; o.className = cl || ''; l.forEach(function (b) { if (b) o.appendChild(b); }); }; K.viser = function (id) { var b = document.getElementById(id), a = document.activeElement; if (b && (!a || a === document.body || !document.contains(a))) b.focus({ preventScroll: true }); };
  K.compteur = function (n, total, nom) { var s = el('span', 'pas'), k; s.setAttribute('role', 'img'); s.setAttribute('aria-label', (nom ? nom + ' : ' : '') + n + ' sur ' + total); for (k = 0; k < total; k++) s.appendChild(el('i', k < n ? 'vu' : '')); return s; };
  K.ouvrir = function (id, a) { x = id; window.scrollTo(0, 0); var l = K.actes(id); K.aller(l.some(function (q) { return q[0] === a; }) ? a : l[0][0]); };
  K.aller = function (a) { var m = W.un(x); K.ecran('jouer', m.nom, m.salle); $('#mesures').innerHTML = ''; acte = a; K.etape = ''; K.E = {}; document.body.dataset.acte = a; K.adresse(x + (a === A[x].actes[0][0] ? '' : '/' + a)); onglets(); V.neuve(); var l = a === 'derriere'; $('#livre').hidden = !l; $('#scene').hidden = $('#cote').hidden = l; $('#bulle').textContent = ''; K.outils([]); $('#scene').setAttribute('aria-label', m.nom); $('#cote').scrollTop = 0; if (l) derriere(); else { V.taille(); A[x][a](); V.sale = true; } };
  K.suite = function () { var v = carnet.vus[x], n = K.actes(x).filter(function (a) { return !v[a[0]]; })[0]; return n ? K.bouton(n[0] === 'derriere' ? 'L’histoire vraie' : n[1], 'un large', function () { K.aller(n[0]); }, 'apres') : K.bouton('Une autre découverte', 'un large', function () { K.accueil(true); }, 'apres'); };
  K.fini = function (t, l, cl) { K.fait(); K.etape = 'fini'; S.bruit('oui', 0.35); if (t) K.dit(t); K.outils([K.suite()].concat(l || []), cl); K.viser('apres'); };

  /* ---------- la toile ---------- */
  var toile = $('#toile'), zone = $('#scene'), g = toile.getContext('2d'), V = K.V = { W: 0, h: 0, d: 1, sale: true }, tient = null, cache = {};
  V.neuve = function () { V.peint = null; V.anime = false; V.bas = V.bouge = V.haut = V.fleche = V.ok = V.touche = null; V.sale = true; tient = null; };
  V.taille = function () { var r = zone.getBoundingClientRect(), d = Math.min(2, window.devicePixelRatio || 1), w = Math.round(r.width), h = Math.round(r.height); if (!w || !h) return; if (w === V.W && h === V.h && d === V.d) return; V.W = w; V.h = h; V.d = d; toile.width = w * d; toile.height = h * d; V.sale = true; cache = {}; };
  function image() { requestAnimationFrame(image); if (ici !== 'jouer' || acte === 'derriere' || document.hidden) return; V.taille(); var a = typeof V.anime === 'function' ? V.anime() : V.anime; if (!V.peint || !V.W || (!a && !V.sale)) return; V.sale = false; g.setTransform(V.d, 0, 0, V.d, 0, 0); g.clearRect(0, 0, V.W, V.h); V.peint(g, S.ici()); V.images = (V.images || 0) + 1; } requestAnimationFrame(image);
  function ou(ev) { var r = toile.getBoundingClientRect(); return [ev.clientX - r.left, ev.clientY - r.top]; }
  zone.addEventListener('pointerdown', function (ev) { if (tient !== null || ev.button > 0) return; tient = ev.pointerId; try { zone.setPointerCapture(ev.pointerId); } catch (e) { /* vieux navigateur */ } if (V.bas) V.bas(ou(ev), ev); V.sale = true; });
  zone.addEventListener('pointermove', function (ev) { if (ev.pointerId !== tient) return; if (V.bouge) V.bouge(ou(ev)); V.sale = true; });
  ['pointerup', 'pointercancel'].forEach(function (k) { zone.addEventListener(k, function (ev) { if (ev.pointerId !== tient) return; tient = null; if (V.haut) V.haut(ou(ev), k === 'pointercancel'); V.sale = true; }); });
  document.addEventListener('keydown', function (ev) {
    if (ici !== 'jouer' || ev.ctrlKey || ev.metaKey || ev.altKey) return; if (ev.key === 'Escape') { K.accueil(true); return; } if (V.touche && V.touche(ev)) { ev.preventDefault(); V.sale = true; return; }
    if (document.activeElement !== zone) return; var f = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[ev.key]; if (f && V.fleche) { V.fleche(f[0], f[1]); ev.preventDefault(); V.sale = true; } else if ((ev.key === 'Enter' || ev.key === ' ') && V.ok) { V.ok(); ev.preventDefault(); V.sale = true; }
  });

  /* ---------- le décor (gardé d'une image à l'autre) ---------- */
  K.decor = function (g, nom, cam) { var k = nom + '|' + cam.cle, d = V.d, q = cache[k]; if (!q) { var c = document.createElement('canvas'); c.width = cam.L * d; c.height = cam.H * d; q = c.getContext('2d'); q.scale(d, d); R.Lieux.peint(q, nom, cam); if (Object.keys(cache).length > 7) cache = {}; cache[k] = q = c; } g.drawImage(q, 0, 0, cam.L, cam.H); };
  K.etiquette = function (g, t, X, Y, col, taille) { g.save(); g.font = '700 ' + (taille || 15) + 'px "Baloo 2", system-ui, sans-serif'; g.textAlign = 'center'; g.textBaseline = 'middle'; var l = g.measureText(t).width + 18, h = (taille || 15) + 11; X = Math.max(l / 2 + 4, Math.min(V.W - l / 2 - 4, X)); g.fillStyle = 'rgba(20,14,30,.82)'; g.beginPath(); if (g.roundRect) g.roundRect(X - l / 2, Y - h / 2, l, h, h / 2); else g.rect(X - l / 2, Y - h / 2, l, h); g.fill(); g.fillStyle = col || '#fbf3e4'; g.fillText(t, X, Y + 1.5); g.restore(); };
  // glisser d'une valeur à l'autre, en douceur (ou d'un coup, si l'on préfère le calme)
  K.vers = function (a, b, dt, v) { if (calme) return b; return a + (b - a) * (1 - Math.exp(-dt * (v || 7))); };

  /* ---------- l'histoire derrière ---------- */
  var CL = 'Cleveland Museum of Art, accès libre (CC0)', ART = 'https://www.clevelandart.org/art/';
  var VRAIES = K.VRAIES = {
    terre: [['vraies/monnaie.webp', 900, 453, 'Une pièce d’argent frappée à Alexandrie vers 306 avant notre ère, une trentaine d’années avant la naissance d’Ératosthène. À gauche, Alexandre, qui a donné son nom à la ville.', 'Tétradrachme, règne de Ptolémée Ier, Alexandrie. ' + CL, ART + '1916.994']],
    chambre: [['vraies/bol.webp', 900, 810, 'Un bol peint au Caire, au temps d’Ibn al-Haytham. Regarde : une antilope. Il brille comme du métal.', 'Bol lustré à l’antilope, Fustat, Égypte, onzième siècle. ' + CL, ART + '1944.476']],
    prisme: [['vraies/astrologue.webp', 609, 893, 'L’habit d’un astrologue, imaginé par un graveur au temps de Newton : ceux qui étudiaient le ciel faisaient rire et rêver.', '« Habit d’astrologue », estampe, fin du dix-septième siècle. ' + CL, ART + '2001.13']],
    ada: [['vraies/tissage.webp', 900, 454, 'Rien n’est dessiné : tout est tissé en soie, sur un métier Jacquard. Des cartes trouées lèvent les bons fils. La machine de Babbage devait se servir de cartes comme celles-là.', '« Vue de Coventry », soie tissée, vingtième siècle. ' + CL, ART + '1988.1054']],
    etoiles: [['vraies/lune.webp', 674, 900, 'La Lune, photographiée à Paris au temps d’Henrietta Leavitt. Elle aussi étudiait le ciel sur des photos.', 'Loewy et Puiseux, « Photographie lunaire », Observatoire de Paris. ' + CL, ART + '2011.172']]
  };
  function derriere() {
    var t = K.T[x], m = W.un(x), Z = $('#livre'), P = el('div', 'papier'), prem, HP = svg('<path d="M4 9.500h3.500L12 5.500v13l-4.500-4H4z" fill="currentColor"/><path d="M15.500 9a4 4 0 0 1 0 6M18 6.500a7.600 7.600 0 0 1 0 11"/>'); Z.innerHTML = ''; Z.appendChild(P); Z.scrollTop = 0; var f = el('p', 'fiche'); f.appendChild(el('b', '', m.nom)); f.appendChild(document.createTextNode(insec(t.ou + '. ' + K.long(W.RESUME[x])))); P.appendChild(f);
    function carte(q, cl, tampon) { var s = el('section', 'fond ' + (cl || '')), d = K.long(q.d), b = el('button', 'lire'); s.appendChild(b); if (tampon) s.appendChild(el('p', 'tampon', tampon)); s.appendChild(el('h2', '', q.t)); s.appendChild(el('p', '', d)); b.type = 'button'; b.innerHTML = HP; b.setAttribute('aria-label', 'Écouter : ' + q.t); b.onclick = function () { dernier = [q.t + '. ' + d]; S.dire(dernier[0]); }; P.appendChild(s); return q.t + '. ' + (tampon ? tampon + '. ' : '') + d; }
    t.histoire.forEach(function (q) { var s = carte(q, q.sorte || '', q.sorte === 'legende' ? 'Une légende' : q.sorte === 'discute' ? 'On en discute encore' : ''); prem = prem || s; }); carte(t.pourquoi, 'science', 'Pourquoi c’est vrai'); carte(t.maison, 'chez', t.maison.adulte ? 'En vrai, à la maison, avec un grand' : 'En vrai, à la maison'); carte({ t: 'À raconter ce soir', d: t.soir }, 'soir', 'Pour toute la famille');
    if (VRAIES[x]) { var v = el('section', 'vraies'); v.appendChild(el('h2', '', 'Pour de vrai')); VRAIES[x].forEach(function (q) { var fi = el('figure'), im = el('img'), c = el('figcaption', '', q[3]), a = el('a', '', q[4]); im.src = q[0]; im.alt = q[3]; im.loading = 'lazy'; if (q[1]) { im.width = q[1]; im.height = q[2]; } a.href = q[5]; a.target = '_blank'; a.rel = 'noopener'; fi.appendChild(im); fi.appendChild(c); fi.appendChild(a); v.appendChild(fi); }); P.appendChild(v); }
    var d = el('section', 'voisins'); d.appendChild(el('h2', '', 'Pour aller plus loin')); W.voisins(x).forEach(function (k) { var n = W.un(k[0]), q = W.DEHORS[k[0]]; if (n) voisin(d, '#' + n.id, 'vignettes/' + n.id + '.webp', n.nom, k[1]); else if (q) voisin(d, q[1], q[2], q[0], k[1]); }); voisin(d, K.ETOILE + x, null, 'Son étoile', 'Tout ce qui touche à cela, dans la carte du ciel.'); P.appendChild(d); P.appendChild(K.bouton('Une autre découverte', 'un', function () { K.accueil(true); }, 'autre')); K.fait('derriere'); dernier = [prem]; S.dire(prem);
  }
  function voisin(z, href, m, nom, pourquoi) { var a = el('a', 'voisin'), t = el('span'); a.href = href; if (m) { var k = el('img'); k.src = m; k.alt = ''; k.width = 76; k.height = 57; a.appendChild(k); } else { var c = el('span', 'ciel'); c.innerHTML = '<svg viewBox="0 0 100 100" aria-hidden="true"><path d="M50 50L22 30M50 50L80 34M50 50L46 82" stroke="#8f9ae0" stroke-width="5"/><circle cx="50" cy="50" r="13" fill="#ffd45c"/><circle cx="22" cy="30" r="8" fill="#fff"/><circle cx="80" cy="34" r="8" fill="#fff"/><circle cx="46" cy="82" r="8" fill="#fff"/></svg>'; a.appendChild(c); } t.appendChild(el('b', '', nom)); t.appendChild(document.createTextNode(insec(pourquoi))); a.appendChild(t); z.appendChild(a); }
  K.dernier = function () { return dernier ? dernier[0] : ''; }; R.Plateau = K;
})(window);
