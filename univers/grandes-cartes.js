/* « Toutes les matières » (avant : « Les grandes cartes »). Un dessin par sens : une maison et ses pièces (maison.js), une frise (frise.js), un escalier (frise.js), la vraie carte du monde (carte-du-monde.js). Trois temps, toujours les mêmes : voir l'ensemble (une carte), relier (les ponts), approfondir (« Et pourquoi ? »). Puis on refait la carte soi-même.
 * Les textes : grandes-cartes-liste.js ; les images : grandes-cartes-images.js ; les pièces des maisons : maison-scenes.js.
 * L'adresse dit où l'on est : #geo (une carte), #geo.afrique (une branche), #geo.mali (une idée), #ponts, #construire-geo, #papier-geo, #escalier-calcul.
 * Gardé sur l'appareil : grandes-cartes-v1 { idees: { id: 1 }, ponts: { id: 1 }, faites: { carte: 1 }, papier: { carte: branches retrouvées }, ranges: { carte: { objet: 1 } } }. Une idée déjà connue ailleurs s'allume aussi (connues.js).
 * Les points, une seule fois chacun, par Joueurs.recompenser : une branche ouverte en entier, une planche de ponts, une carte reconstruite. Le papier n'en donne pas : l'enfant se corrige lui-même, sans rien à gagner à tricher.
 * Tout est ouvert. Une erreur ne coûte rien. La photo de la feuille ne quitte pas la page : elle n'est ni envoyée ni gardée. */
(function () {
  'use strict';
  var G = window.GRANDES_CARTES, I = window.IMAGES_CARTES, SC = window.SCENES_MAISON, J = window.Joueurs, V = window.VOIX, CLE = 'grandes-cartes-v1', page = document.getElementById('page'), bas = document.getElementById('bas'), titre = document.getElementById('titre'), retour = document.getElementById('retour');
  function objet(x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; }
  var lu = {}; try { lu = objet(JSON.parse(localStorage.getItem(CLE))); } catch (e) { /* sans mémoire */ }
  var memo = { idees: objet(lu.idees), ponts: objet(lu.ponts), faites: objet(lu.faites), papier: objet(lu.papier), ranges: objet(lu.ranges) }, ON = {}, ici = {}, carteVue = null, jeu = null, phrase = 0;
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* on joue sans mémoire */ } }
  var N = (function () { try { var d = J && J.actif() && J.difficulte ? J.difficulte() : null; return d === null || isNaN(d) ? 7 : +d; } catch (e) { return 7; } })(), petit = N < 6.5, grand = N >= 9;
  function insec(t) { return String(t).replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3})/g, '$1\u00a0'); }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = insec(t); return e; }
  function bouton(c, t, f, icone) { var b = el('button', c, t); b.type = 'button'; if (icone) b.insertAdjacentHTML('afterbegin', icone); b.onclick = f; return b; }
  function met(z) { for (var i = 1; i < arguments.length; i++) if (arguments[i]) z.appendChild(arguments[i]); return z; }
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }
  function vue(k, c) { var v = el('span', 'vue'); if (c) v.style.setProperty('--c', c); v.innerHTML = I.de(k); if (v.querySelector('.plat')) v.classList.add('plate'); return v; }
  function vueDe(h) { var v = el('span', 'vue'); v.innerHTML = h; return v; }
  function entiere(t) { return /[.!?…]$/.test(t) ? t : t + '.'; }
  function signe(d) { return '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="' + d + '"/></svg>'; }
  var S = { pont: signe('M2 18h20M4 18v-6M20 18v-6M4 12q8-9 16 0M9 18v-8M15 18v-8'), mains: signe('M12 3v6M12 15v6M4 6l5 4M20 6l-5 4M4 18l5-4M20 18l-5-4M12 9a3 3 0 1 0 0 6 3 3 0 0 0 0-6'), crayon: signe('M4 20l1-5L16 4l4 4L9 19zM13 7l4 4'), jouer: signe('M7 4l13 8-13 8z'), creuser: signe('M12 3v15M5 12l7 7 7-7'), carte: signe('M3 6l6-2 6 2 6-2v14l-6 2-6-2-6 2zM9 4v14M15 6v14'), etoile: signe('M12 3l2.600 5.600 6 .7-4.500 4.100 1.200 6L12 16.400l-5.300 3 1.200-6L3.400 9.300l6-.7z'), marches: signe('M3 20h4.500v-4.500H12V11h4.500V6.500H21M4 10l7-7M7 3h4v4'), photo: signe('M3 8h4l2-3h6l2 3h4v11H3zM12 10a3.500 3.500 0 1 0 0 7 3.500 3.500 0 0 0 0-7') };

  /* ---------- dire, payer, allumer ---------- */
  function dit(t, aussi) { document.getElementById('dit').textContent = insec(t); if (carteVue && carteVue.placer && carteVue.zone && carteVue.zone.isConnected) carteVue.placer(); V.dire(t + (aussi ? ' ' + aussi : '')); }
  function payer(quoi, motif, n) { try { var j = J && J.actif(); if (j && J.recompenser) return J.recompenser(j.id, 'univers', 'grandes-cartes ' + quoi, 'Toutes les matières : ' + motif, n); } catch (e) { /* sans joueur */ } return null; }
  function relire() {
    var e = {}, v = {}, liens = {}; Object.keys(G.idee).forEach(function (k) { var i = G.idee[k], x = G.etoile(i); if (x[0] === 'j' && i.lien.indexOf('#') > 0) return; e[x] = { sorte: x[0] === 'j' ? 'jeu' : x[0] === 's' ? 'savoir' : 'autre' }; v[x] = []; (liens[x] = liens[x] || []).push(k); });
    ON = {}; try { var c = window.CONNUES({ etoiles: e, voisins: v }).on; Object.keys(c).forEach(function (x) { (liens[x] || []).forEach(function (k) { ON[k] = 1; }); }); } catch (x) { /* sans le reste de la mémoire */ }
    Object.keys(memo.idees).forEach(function (k) { if (memo.idees[k]) ON[k] = 1; });
  }
  function part(b) { return b.idees.filter(function (i) { return ON[i.id]; }).length / b.idees.length; }
  // la façon de penser a un nom : une phrase de temps en temps, jamais pour les plus jeunes
  var PENSER = { branche: ['Tu as regardé l’ensemble avant le détail. Fais pareil avec un livre : d’abord les titres.', 'Tu as demandé pourquoi deux fois de suite. C’est comme cela qu’on creuse.', 'Tu sais toujours où tu es. Un détail se retient mieux quand il a sa place.'], pont: ['Relier deux idées, c’est les retenir toutes les deux.', 'Quand tu apprends une chose, demande-toi : à quoi ressemble-t-elle ?'], construire: ['Tu as rangé avant d’apprendre par cœur : peu de boîtes, chacune avec son nom.', 'La refaire soi-même, c’est le meilleur moyen de la garder.'] };
  function penser(k) { if (petit) return ''; phrase++; return phrase % 2 ? PENSER[k][Math.floor(phrase / 2) % PENSER[k].length] : ''; }

  function ecran(nom, t, monte, dire) {
    if (carteVue) { carteVue.fin(); carteVue = null; } jeu = null; page.textContent = ''; bas.textContent = ''; document.body.dataset.ecran = nom; titre.textContent = insec(t); retour.href = monte === null ? '../jeux/' : monte ? '#' + monte : '#'; retour.setAttribute('aria-label', monte === null ? 'Retour aux jeux' : monte && monte.indexOf('.') > 0 ? 'Revenir un cran plus haut' : monte ? 'Revenir à la carte' : 'Toutes les matières'); page.scrollTop = 0;
  }
  function scene(b) { return SC.a(b.id) ? SC.de(b.id) : I.de(b.img); }
  function lampes(b) { return b.idees.map(function (i) { return !!ON[i.id]; }); }
  function noeud(b) { return { id: b.id, nom: b.nom, html: scene(b), coul: b.coul, coeur: b.coeur, part: part(b), lampes: lampes(b), date: insec(b.date) }; }

  /* ---------- la carte du bon dessin : le monde sur une vraie carte, l'histoire sur une frise, le reste dans des maisons ---------- */
  var MONDE = { cadre: { couche: [-150, 78, 172, -52], debout: [-122, 76, 156, -50] }, lieux: { 'geo.amerique': [-88, 20], 'geo.europe': [14, 53], 'geo.asie': [95, 44], 'geo.oceanie': [134, -25], 'geo.afrique': [20, 9] },
    pays: { 'geo.mexique': [-102, 23], 'geo.perou': [-75, -10], 'geo.bresil': [-52, -10], 'geo.france': [2.5, 46.8], 'geo.grece': [22, 39.4], 'geo.luxembourg': [6.1, 49.8], 'geo.chine': [104, 35], 'geo.inde': [79, 22], 'geo.japon': [138, 36.5], 'geo.australie': [134, -25], 'geo.zelande': [171.500, -43.500], 'geo.pacifique': [168, -6], 'geo.egypte': [30, 27], 'geo.mali': [-2, 18], 'geo.madagascar': [47, -19] },
    zooms: { 'geo.amerique': { couche: [-121, 40, -11, -40], debout: [-125, 48, -32, -48] }, 'geo.europe': { couche: [-26, 60, 50, 34], debout: [-14, 64, 32, 30] }, 'geo.asie': { couche: [45, 56, 170, -4], debout: [62, 66, 152, -12] }, 'geo.oceanie': { couche: [90, 8, 206, -52], debout: [102, 26, 194, -74] }, 'geo.afrique': { couche: [-20, 38, 55, -36], debout: [-22, 48, 56, -46] } } };
  function points(b) { if (!part(b)) return '<span></span>'; return '<span class="gm-points">' + b.idees.map(function (i) { return '<i' + (ON[i.id] ? ' class="la"' : '') + '></i>'; }).join('') + '</span>'; }
  // muet : pour construire ou comparer, rien n'est encore montré sur les terres
  function dessiner(zone, c, branches, toucher, muet) {
    if (c.forme === 'frise') return window.Frise(zone, { branches: branches, entre: true, bout: { html: SC.de('toi'), nom: 'Toi' }, toucher: toucher });
    if (c.forme === 'maison') return window.Maison(zone, { toits: c.toits, noms: c.coeurs.map(function (x) { return x[0]; }), branches: branches, toucher: toucher });
    branches.forEach(function (x) { x.html = muet ? '<span></span>' : points(G.branche[x.id]); }); return window.CarteDuMonde(zone, { fond: I.fond(), cadre: MONDE.cadre, lieux: MONDE.lieux, branches: branches, toucher: toucher });
  }
  function sous(sur) { if (!sur || !sur.closest) return ''; var b = sur.closest('.gc-branche'), t = !b && sur.closest('[data-terre]'); return b ? b.dataset.id : t ? Object.keys(G.branche).filter(function (k) { return G.branche[k].nom === t.dataset.terre; })[0] : ''; }

  /* ---------- 1. l'entrée : huit cartes, toutes visibles ---------- */
  function accueil() {
    ecran('accueil', 'Toutes les matières', null); var z = el('div', 'accueil');
    G.cartes.forEach(function (c) {
      var b = bouton('tuile', '', function () { location.hash = c.id; }), v = el('span', 'vues' + (c.coeurs.length > 1 ? ' deux' : '')), p = el('span', 'points'); b.dataset.id = c.id; b.style.setProperty('--c', c.coeurs[0][2]);
      if (c.forme === 'monde') { var w = vue(c.coeurs[0][1]); w.style.setProperty('--k', c.coeurs[0][2]); v.appendChild(w); } else v.innerHTML = SC.petite(c); c.branches.forEach(function (x) { var i = el('i'); i.style.setProperty('--k', x.coul); i.style.setProperty('--part', part(x)); p.appendChild(i); }); met(z, met(b, v, el('b', '', c.titre), p));
    });
    page.appendChild(z); var n = G.ponts.filter(function (p) { return memo.ponts[p.id]; }).length;
    met(bas, bouton('gros oui', 'Construire des ponts', function () { location.hash = 'ponts'; }, S.pont), lienVers('gros', 'Tout l’univers', './', S.etoile));
    dit('Des maisons, une frise, une carte. Où veux-tu entrer ?', n ? 'Tu as construit ' + (n > 1 ? n + ' ponts.' : 'un pont.') : 'Ou construis un pont entre deux matières.');
  }
  function lienVers(c, t, h, icone) { var a = el('a', c, t); a.href = h; if (icone) a.insertAdjacentHTML('afterbegin', icone); return a; }

  /* ---------- 2. une carte ---------- */
  function carte(c) {
    ecran('carte', c.titre, ''); var suivante = c.branches.filter(function (b) { return part(b) < 1; })[0], perdu = null;
    function plus() { dit(c.plus[1]); }
    carteVue = dessiner(page, c, c.branches.map(function (b) { var x = noeud(b); x.ici = c.forme === 'monde' && b === suivante; return x; }), function (id) { if (perdu && perdu.pris()) perdu.essayer(id); else location.hash = id; }); if (c.perdus.length) perdu = perdre(c);
    met(bas, bouton('gros', c.plus[0], plus), bouton('gros oui', c.forme === 'monde' ? 'Placer les pays' : c.forme === 'frise' ? 'Refaire la frise' : c.toits.length > 1 ? 'Ranger les maisons' : 'Ranger la maison', function () { location.hash = 'construire-' + c.id; }, S.mains)); if (memo.faites[c.id]) bas.appendChild(bouton('gros', 'De mémoire', function () { location.hash = 'papier-' + c.id; }, S.crayon));
    dit(suivante || c.forme !== 'monde' ? c.dit : 'Tu as visité toutes les terres ! Sais-tu placer les pays ?', suivante ? c.aussi : c.forme === 'monde' ? '' : 'Tu as tout ouvert ! Sais-tu la refaire toi-même ?');
  }

  // un objet est resté dehors : dans quelle pièce irait-il ? On devine d'abord, on voit ensuite. Sans lui, toucher une pièce l'ouvre.
  function perdre(c) {
    var faits = objet(memo.ranges[c.id]), x = c.perdus.filter(function (o) { return !faits[o.id]; })[0], pris = false, b; if (!x) return null;
    b = bouton('perdu', '', null); b.dataset.objet = x.id; b.dataset.ou = x.ou; var v = el('span', 'vue'); v.innerHTML = SC.objet(x.id); met(b, v, el('span', '', 'Où ranger ' + x.nom + ' ?')); carteVue.zone.appendChild(b);
    function placer() { var j = carteVue.jardin, haute; if (!j) return; haute = j[3] > 90; b.classList.toggle('haute', haute); b.style.fontSize = ''; for (var f = parseFloat(getComputedStyle(b).fontSize); haute && f > 15 && b.lastChild.scrollWidth > j[2] - 26; f--) b.style.fontSize = f - 1 + 'px'; b.style.maxWidth = haute ? j[2] - 4 + 'px' : ''; b.style.left = j[0] + j[2] / 2 + 'px'; b.style.bottom = Math.max(3, Math.min(carteVue.zone.clientHeight - b.offsetHeight - 4, carteVue.zone.clientHeight - j[1] - j[3] / 2 - b.offsetHeight / 2)) + 'px'; }
    carteVue.quand = placer; placer();
    function prendre(oui) { pris = oui; b.classList.toggle('prise', oui); if (oui) dit('Où rangerais-tu ' + x.nom + ' ? Touche une pièce.'); }
    function essayer(id) {
      var e = carteVue.noeud(id), B = G.branche[id]; if (id !== x.ou) { e.classList.remove('non-la'); void e.offsetWidth; e.classList.add('non-la'); return dit('Ici, c’est « ' + B.nom + ' ». ' + B.dit + ' Cherche encore !'); }
      var q = e.firstChild.appendChild(el('span', 'poses')), s = q.appendChild(el('span')); s.innerHTML = SC.objet(x.id); pris = false; b.remove(); carteVue.quand = null; faits[x.id] = 1; memo.ranges[c.id] = faits; garder(); e.classList.add('trouvee');
      bas.textContent = ''; met(bas, bouton('gros oui', 'Entrer', function () { location.hash = id; }, S.jouer), bouton('gros', 'Revoir la maison', function () { carte(c); }, S.carte)); dit('Oui ! ' + x.dit); jeu = { range: x.id };
    }
    b.onclick = function (e) { if (e.detail === 0) prendre(!pris); };
    b.addEventListener('pointerdown', function (e) { e.preventDefault(); var avant = pris; suivre(e, b, function (dx, dy) { if (!pris) prendre(true); b.classList.add('tenue'); b.style.transform = 'translate(-50%,0) translate(' + dx + 'px,' + dy + 'px) scale(.8)'; }, function (sur, tire) { b.classList.remove('tenue'); b.style.transform = ''; if (!tire) return prendre(!avant); var k = sous(sur); if (k) essayer(k); }); });
    return { pris: function () { return pris; }, essayer: essayer };
  }

  /* ---------- l'escalier : une marche aide à monter la suivante ---------- */
  function escalier(e) {
    ecran('escalier', e.titre, e.branche); var lien = null;
    function va(id, b) { var m = e.marches.filter(function (x) { return x[0] === id; })[0]; [].forEach.call(page.querySelectorAll('.ici'), function (x) { x.classList.remove('ici'); }); b.classList.add('ici'); dit(m[3]); if (lien) lien.remove(); lien = lienVers('gros oui', 'J’essaie', m[4], S.jouer); bas.appendChild(lien); jeu = { marche: id }; }
    carteVue = window.Escalier(page, { bas: { html: SC.de('grimpe') }, toucher: va, branches: e.marches.map(function (m) { return { id: m[0], nom: m[1], coul: m[2], html: SC.de('marche.' + m[0]) }; }) });
    met(bas, bouton('gros', 'Revenir à la pièce', function () { location.hash = e.branche; }, S.carte)); dit(e.dit);
  }

  /* ---------- une branche : on entre dans la pièce, ou dans l'époque ---------- */
  function branche(b) {
    ecran('branche', b.nom, b.carte.id); var i0 = b.idees.filter(function (i) { return !ON[i.id]; })[0];
    var frise = b.carte.forme === 'frise', l = frise ? b.idees.slice().sort(function (x, y) { return G.rang(x) - G.rang(y); }) : b.idees, L = l.map(function (i) { return { id: i.id, nom: i.nom, html: I.de(i.img), coul: b.coul, part: ON[i.id] ? 1 : 0, ici: b.carte.forme === 'monde' && i === i0, date: insec(i.date) }; }); function va(id) { location.hash = id; }
    carteVue = b.carte.forme === 'monde' ? window.CarteDuMonde(page, { fond: I.fond(b.nom, b.idees.map(function (i) { return i.pays; })), cadre: MONDE.zooms[b.id], lieux: MONDE.pays, bulles: true, branches: L, toucher: va })
      : frise ? window.Frise(page, { branches: L, entre: false, bout: b === b.carte.branches[b.carte.branches.length - 1] ? { html: SC.de('toi'), nom: 'Toi' } : null, toucher: va })
      : window.Piece(page, { fond: scene(b), coul: b.coul, branches: L, toucher: va });
    Object.keys(G.escalier).forEach(function (k) { if (G.escalier[k].branche === b.id) bas.appendChild(bouton('gros oui', G.escalier[k].titre, function () { location.hash = 'escalier-' + k; }, S.marches)); });
    met(bas, bouton('gros', b.carte.forme === 'monde' ? 'Le monde' : frise ? 'Toute la frise' : 'Toute la maison', function () { location.hash = b.carte.id; }, S.carte)); dit(b.dit);
  }

  /* ---------- 3. une idée, puis « Et pourquoi ? » ---------- */
  // deux « et pourquoi ? » allument l'idée ; dès 9 ans il y en a parfois un troisième, pour le plaisir d'aller plus loin
  function idee(i) {
    var c = i.branche.coul, z = el('div', 'idee'), im = el('div', 'images'), d = el('div', 'creuse'), k = 0, pq = grand ? i.pq : i.pq.slice(0, 2), qui = I.credit(i.img), vu = met(el('div', 'tableau'), im); ecran('idee', i.nom, i.branche.id); z.style.setProperty('--c', c);
    im.appendChild(vue(i.img)); if (i.pays && i.img !== 'g:' + i.pays) { im.appendChild(vue('g:' + i.pays)); im.classList.add('deux'); } if (qui) { var a = lienVers('credit', 'Image : ' + qui[0] + ', ' + qui[1], qui[2]); a.target = '_blank'; a.rel = 'noopener'; vu.appendChild(a); } met(page, met(z, vu, d));
    function pas() { var p = el('div', 'pas'); p.setAttribute('aria-hidden', 'true'); pq.forEach(function (x, n) { p.appendChild(el('i', n < k ? 'fait' : n === k ? 'la' : '')); }); return p; }
    function question(avant) {
      var q = pq[k], r = el('div', q.non ? 'choix' : 'suite'), faute = 0; d.textContent = ''; met(d, pas(), el('h2', 'surgit', q.q), r); jeu = { id: i.id, k: k, bon: q.r, non: q.non };
      if (q.non) { var l = melange([[q.r, 1], [q.non, 0]]); l.forEach(function (x) { var b = bouton('', x[0], function () { if (x[1]) return reponse(true); b.classList.add('non'); b.disabled = true; faute++; V.dire('Pas cette fois. Alors, c’est l’autre ! Touche-la.'); }); b.dataset.bon = x[1]; r.appendChild(b); }); var tete = (avant ? avant + ' ' : '') + q.q + ' ', oral = tete + l[0][0].replace(/[.!]$/, '') + ' ? Ou bien : ' + l[1][0].replace(/[.!]$/, '') + ' ?';
        if (window.Langues && Langues.dit) Langues.dit(tete + entiere(l[0][0]) + ' Ou bien : ' + entiere(l[1][0]), oral); V.dire(oral); }      // dans une autre langue, chaque réponse garde son point : on retrouve ainsi les phrases déjà traduites
      else { r.appendChild(bouton('gros oui', 'J’ai mon idée : voir', function () { reponse(false); }, S.creuser)); V.dire(q.q + ' Dis ton idée tout haut, puis regarde.'); }
    }
    function reponse(choisi) {
      var q = pq[k], s = el('div', 'suite'), fini, neuf, B = i.branche; k++; fini = k >= pq.length; d.textContent = ''; met(d, pas(), el('h2', '', q.q), el('p', 'rep surgit', q.r), s); jeu = { id: i.id, k: k, reponse: 1 };
      if (k >= (petit ? 1 : 2) && !memo.idees[i.id]) { memo.idees[i.id] = 1; neuf = 1; garder(); relire(); }
      if (!fini) s.appendChild(bouton('gros oui', 'Et pourquoi ?', function () { question(); }, S.creuser)); s.appendChild(lienVers('gros' + (fini ? ' oui' : ''), 'J’essaie', i.lien, S.jouer));
      if (fini) s.appendChild(bouton('gros', 'La suite', function () { location.hash = B.id; }, S.carte)); if (fini && !petit) s.appendChild(lienVers('src', 'Ses voisines', './#' + G.etoile(i)));
      if (q.src) { var a = lienVers('src', 'La source', q.src); a.target = '_blank'; a.rel = 'noopener'; s.appendChild(a); }
      var t = (choisi ? 'Oui ! ' : '') + q.r; if (neuf && B.idees.every(function (x) { return memo.idees[x.id]; })) { payer('branche ' + B.id, B.nom, 3); t += ' « ' + B.nom + ' » : tu as tout découvert !'; var m = penser('branche'); if (m) { d.insertBefore(el('p', 'rep', m), s); t += ' ' + m; } } V.dire(t);
    }
    document.getElementById('dit').textContent = insec(i.dit); question(i.dit);
  }

  /* ---------- faire glisser, ou toucher : les deux marchent. tenir(e, bouge, lache) ---------- */
  function suivre(e, b, bouge, lache) {
    var x0 = e.clientX, y0 = e.clientY, tire = false; function m(v) { if (v.pointerId !== e.pointerId) return; if (!tire && Math.hypot(v.clientX - x0, v.clientY - y0) < 9) return; tire = true; bouge(v.clientX - x0, v.clientY - y0, v); }
    function f(v) { if (v.pointerId !== e.pointerId) return; removeEventListener('pointermove', m); removeEventListener('pointerup', f); removeEventListener('pointercancel', f); lache(tire && v.type === 'pointerup' ? document.elementFromPoint(v.clientX, v.clientY) : null, tire); }
    addEventListener('pointermove', m); addEventListener('pointerup', f); addEventListener('pointercancel', f);
  }

  var NOM = { monde: 'La carte', frise: 'La frise', maison: 'La maison' };

  /* ---------- 4. construire : tout est dehors, on range ---------- */
  function construire(c) {
    ecran('construire', c.titre, c.id); var z = el('div', 'construire'), lieu = el('div', 'carte'), P = el('div', 'piece'), ordre = c.forme === 'frise', l, n = 0, rate = 0, fautes = 0; page.appendChild(met(z, lieu, P));
    var L = c.branches.map(function (b) { return ordre ? { id: b.id, nom: '?', html: '?', coul: '#a9b2c8', coeur: b.coeur } : { id: b.id, nom: b.nom, html: scene(b), coul: b.coul, coeur: b.coeur }; }); carteVue = dessiner(lieu, c, L, poser, true);
    if (ordre) c.branches.forEach(function (b, i) { var e = carteVue.noeud(b.id); e.classList.add('vide'); e.setAttribute('aria-label', 'La place ' + (i + 1)); });
    function idees() { ordre = false; n = 0; l = melange([].concat.apply([], c.branches.map(function (b) { return melange(b.idees).slice(0, petit || c.branches.length > 5 ? 1 : 2); }))); }
    if (ordre) { do { l = melange(c.branches); } while (l[0] === c.branches[0]); } else idees();
    function cible() { return ordre ? l[n].id : l[n].branche.id; }
    function montrer(avant) { rate = 0; var x = l[n]; P.textContent = ''; P.style.transform = ''; met(P, x.idees && SC.a(x.id) ? vueDe(scene(x)) : vue(x.img), el('span', '', x.nom)); jeu = { cible: cible(), n: n, sur: l.length }; dit(ordre ? '« ' + x.nom + ' » : où, sur la frise ? Le plus ancien est au début.' : '' + '« ' + x.nom + ' » : ' + (c.forme === 'monde' ? 'où est-ce, sur la carte du monde ?' : c.forme === 'frise' ? 'à quelle époque ?' : 'dans quelle pièce ?')); if (avant) V.dire(avant + ' « ' + x.nom + ' », c’est où ?'); }
    function poser(id) {
      if (!l || n >= l.length) return; var e = carteVue.noeud(id), x = l[n];
      if (id !== cible()) { rate++; fautes++; e.classList.remove('non-la'); void e.offsetWidth; e.classList.add('non-la'); if (rate > 1) carteVue.noeud(cible()).classList.add('aide'); return dit(x.dit + ' ' + (rate > 1 ? 'Regarde ce qui brille.' : 'Alors, où ?')); }
      e.classList.remove('aide');
      if (ordre) { e.classList.remove('vide'); e.style.setProperty('--c', x.coul); e.querySelector('.gc-dessin').innerHTML = scene(x); e.querySelector('.gc-nom').textContent = x.nom; e.setAttribute('aria-label', x.nom); L.forEach(function (y) { if (y.id === id) y.coul = x.coul; }); carteVue.placer(); }
      else { var q = e.querySelector('.poses') || e.firstChild.appendChild(el('span', 'poses')), s = el('span'); s.innerHTML = I.de(x.img); q.appendChild(s); }
      n++; if (n < l.length) return montrer('Oui !'); if (ordre) { idees(); return montrer('La frise est dans l’ordre ! Maintenant, les idées.'); } fini();
    }
    function fini() {
      jeu = { fini: 1 }; P.remove(); z.style.gridTemplate = 'minmax(0, 1fr) / minmax(0, 1fr)'; lieu.style.gridArea = '1 / 1'; memo.faites[c.id] = 1; garder(); payer('construire ' + c.id, c.titre + ', reconstruite', 3); var m = penser('construire');
      met(bas, bouton('gros oui', 'De mémoire, sur papier', function () { location.hash = 'papier-' + c.id; }, S.crayon), bouton('gros', NOM[c.forme], function () { location.hash = c.id; }, S.carte)); dit((c.forme === 'monde' ? (fautes ? 'Tous les pays sont à leur place !' : 'Tous les pays sont à leur place, sans une erreur !') : c.forme === 'frise' ? (fautes ? 'Ta frise est refaite !' : 'Ta frise est refaite, sans une erreur !') : fautes ? 'Tout est bien rangé !' : 'Tout est bien rangé, sans une erreur !') + (m ? ' ' + m : ''));
    }
    P.addEventListener('pointerdown', function (e) { e.preventDefault(); suivre(e, P, function (dx, dy) { P.classList.add('tenue'); P.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(.8)'; }, function (sur) { P.classList.remove('tenue'); P.style.transform = ''; var k = sous(sur); if (k) poser(k); }); });
    montrer();
  }

  var FEUILLE = '<svg class="main" viewBox="0 0 330 220" aria-hidden="true"><path d="M26 14H304V206H26Z" fill="#fff" stroke="#1d2342" stroke-width="4" stroke-linejoin="round"/>', CRAYON = '<path d="M236 154 246 134 296 84Q306 78 312 86 318 94 311 101L260 150Z" fill="#ffc62e" stroke="#1d2342" stroke-width="4" stroke-linejoin="round"/><path d="M236 154 240 145 246 151Z" fill="#1d2342"/></svg>';
  // des taches d'enfant, chacune à sa place ; ou un ruban coupé en cinq
  var FEUILLES = {
    monde: FEUILLE + '<g fill="none" stroke-width="6" stroke-linejoin="round" stroke-linecap="round"><path stroke="#e2643b" d="M46 52Q66 34 96 48 104 66 86 82 82 92 98 104 116 122 100 144 92 172 84 176 78 150 76 128 70 100 60 84 44 70 46 52Z"/><path stroke="#3f6fd8" d="M142 58Q154 40 174 48 180 64 166 74 148 78 142 58Z"/><path stroke="#2f9d63" d="M146 92Q170 82 186 96 200 112 184 128 182 154 168 158 160 140 158 122 138 112 146 92Z"/><path stroke="#e0a21b" d="M188 50Q222 28 268 46 284 62 262 80 246 104 236 92 226 116 212 96 192 88 188 50Z"/><path stroke="#8a5bd0" stroke-dasharray="2 13" d="M236 152Q226 176 252 180 276 180 274 160 264 146 252 148"/></g>' + CRAYON,
    frise: FEUILLE + '<path d="M36 96H88V126H36Z" fill="#f0d3b8"/><path d="M88 96H134V126H88Z" fill="#fbe0ae"/><path d="M134 96H180V126H134Z" fill="#cfe3c4"/><path d="M36 126V96H226M36 126H226M88 96V126M134 96V126M180 96V126" fill="none" stroke="#1d2342" stroke-width="4" stroke-linecap="round"/><path d="M226 80L262 111 226 142Z" fill="#fff" stroke="#1d2342" stroke-width="4" stroke-linejoin="round"/>' + CRAYON,
    maison: FEUILLE + '<g fill="none" stroke="#1d2342" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"><path d="M88 190V88L148 32 208 88V190Z"/><path d="M88 92H208M88 141H208M148 92V190"/><path stroke="#e2643b" d="M108 108v20M118 108v20M128 108v20"/><path stroke="#2f8fd0" d="M136 78 148 58 160 78Z"/><path stroke="#2f9d63" d="M170 116h18M179 107v18"/><path stroke="#d23f6b" d="M108 156h20v20h-20Z"/></g>' + CRAYON
  };

  /* ---------- 5. de mémoire, sur papier, puis on compare ---------- */
  function papier(c) {
    ecran('papier', c.titre, c.id); var z = el('div', 'papier'), i = el('input'), r = el('label', 'gros', 'Photo de ma feuille'); i.type = 'file'; i.accept = 'image/*'; i.setAttribute('capture', 'environment'); i.id = 'photo'; r.htmlFor = 'photo'; r.insertAdjacentHTML('afterbegin', S.photo);
    z.innerHTML = FEUILLES[c.forme];
    i.onchange = function () { if (i.files && i.files[0]) comparer(c, URL.createObjectURL(i.files[0])); }; page.appendChild(z); met(bas, bouton('gros oui', 'J’ai fini : comparer', function () { comparer(c, ''); }, S.carte), i, r);
    dit((petit ? 'Avec un adulte : p' : 'P') + 'rends une feuille. ' + (c.forme === 'monde' ? 'Dessine le monde de mémoire : cinq grosses taches, chacune à sa place. Et le nom à côté.' : c.forme === 'frise' ? 'Dessine une longue flèche, puis tes cinq époques, dans l’ordre.' : c.toits.length > 1 ? 'Dessine les deux maisons, puis leurs pièces. Un petit dessin dans chacune suffit.' : 'Dessine une maison, puis ses cinq pièces. Un petit dessin dans chacune suffit.'));
  }
  function comparer(c, photo) {
    function pale(id) { if (carteVue.marquer) carteVue.marquer(id, mis[id]); }
    ecran('comparer', c.titre, c.id); var z = el('div', 'comparer' + (photo ? ' avec' : '')), lieu = el('div', 'carte'), mis = {}; if (photo) { var im = el('img', 'photo'); im.src = photo; im.alt = 'Ta feuille'; im.onload = function () { URL.revokeObjectURL(photo); }; z.appendChild(im); } page.appendChild(met(z, lieu));
    carteVue = dessiner(lieu, c, c.branches.map(function (b) { var x = noeud(b); x.part = 0; x.lampes = null; return x; }), function (id, b) { if (mis[id]) delete mis[id]; else mis[id] = 1; b.classList.toggle('oubli', !mis[id]); b.setAttribute('aria-pressed', String(!!mis[id])); pale(id); }, true);
    c.branches.forEach(function (b) { var e = carteVue.noeud(b.id); e.classList.add('oubli'); e.setAttribute('aria-pressed', 'false'); pale(b.id); });
    met(bas, bouton('gros oui', 'Voilà', function () {
      var k = Object.keys(mis).length, n = c.branches.length, o = c.branches.filter(function (b) { return !mis[b.id]; }), avant = memo.papier[c.id] || 0; memo.papier[c.id] = Math.max(k, avant); garder(); bas.textContent = ''; jeu = { fini: 1, k: k };
      if (o.length) bas.appendChild(bouton('gros oui', 'Revoir « ' + o[0].nom + ' »', function () { location.hash = o[0].id; })); met(bas, bouton('gros', NOM[c.forme], function () { location.hash = c.id; }, S.carte));
      dit(k === n ? 'Tu as tout retrouvé ! Elle est dans ta tête, maintenant.' : 'Tu en avais ' + k + ' sur ' + n + '. ' + (avant && k > avant ? 'C’est plus que la dernière fois ! ' : '') + 'Recommence demain, sans regarder : il en viendra d’autres.');
    }, S.etoile)); dit((c.forme === 'monde' ? 'Voici la carte. Touche les terres' : c.forme === 'frise' ? 'Voici la frise. Touche les époques' : 'Voici la maison. Touche les pièces') + ' que tu avais dessinées.');
  }

  /* ---------- 6. les ponts : l'enfant relie, on demande pourquoi, puis on explique ---------- */
  function ponts() {
    ecran('ponts', 'Les ponts', ''); var t = 0, i, L, z = el('div', 'ponts'), X = document.createElementNS('http://www.w3.org/2000/svg', 'svg'), R = {}, prise = null, faits = {}, fautes = 0;
    for (i = 0; i < G.ponts.length / 3; i++) if (!memo.ponts['p' + i * 3] || !memo.ponts['p' + (i * 3 + 1)] || !memo.ponts['p' + (i * 3 + 2)]) { t = i; break; } if (i >= G.ponts.length / 3) t = Math.floor(Math.random() * G.ponts.length / 3);
    L = G.ponts.slice(t * 3, t * 3 + 3); page.appendChild(z); z.appendChild(X);
    function rive(k, cote) { var x = G.idee[k], b = bouton('rive ' + cote, '', null); b.dataset.id = k; b.style.setProperty('--c', x.branche.coul); met(b, vue(x.img), el('b', '', x.nom)); R[k] = b; b.onclick = function (e) { if (e.detail === 0) toucher(k); }; b.addEventListener('pointerdown', function (e) { tenir(e, k); }); z.appendChild(b); }
    melange(L).forEach(function (p) { rive(p.a, 'a'); }); melange(L).forEach(function (p) { rive(p.b, 'b'); });
    function milieu(k) { var a = R[k].firstChild.getBoundingClientRect(), o = z.getBoundingClientRect(); return [a.left + a.width / 2 - o.left, a.top + a.height / 2 - o.top]; }
    function arche(a, b, c, tirets) { var h = Math.min(60, Math.abs(b[0] - a[0]) * 0.18), d = 'M' + a + 'Q' + [(a[0] + b[0]) / 2, (a[1] + b[1]) / 2 - h] + ' ' + b; return '<path d="' + d + '" fill="none" stroke="#fff" stroke-width="16" stroke-linecap="round"/><path d="' + d + '" fill="none" stroke="' + c + '" stroke-width="9" stroke-linecap="round"' + (tirets ? ' stroke-dasharray="1 15"' : '') + '/>'; }
    function tracer(libre) { X.innerHTML = L.filter(function (p) { return faits[p.id]; }).map(function (p) { return arche(milieu(p.a), milieu(p.b), '#ffc62e'); }).join('') + (libre || ''); }
    function lacher() { if (prise) R[prise].classList.remove('prise'); prise = null; tracer(); }
    function cote(k) { return R[k].classList.contains('a') ? 'a' : 'b'; }
    function toucher(k) { if (R[k].disabled) return; if (!prise || cote(prise) === cote(k)) { var meme = prise === k; lacher(); if (meme) return; prise = k; R[k].classList.add('prise'); return dit(G.idee[k].dit + ' Avec quoi, de l’autre côté ?'); } var a = cote(prise) === 'a' ? prise : k, b = a === k ? prise : k; lacher(); relier(a, b); }
    function tenir(e, k) { if (R[k].disabled) return; var o = z.getBoundingClientRect(); suivre(e, R[k], function (dx, dy, v) { if (prise && prise !== k) lacher(); R[k].classList.add('prise'); prise = k; tracer(arche(milieu(k), [v.clientX - o.left, v.clientY - o.top], G.idee[k].branche.coul, 1)); }, function (sur, tire) { if (!tire) return toucher(k); lacher(); var c = sur && sur.closest && sur.closest('.rive'); if (c && !c.disabled && cote(c.dataset.id) !== cote(k)) { if (cote(k) === 'a') relier(k, c.dataset.id); else relier(c.dataset.id, k); } }); }
    function relier(a, b) {
      var p = L.filter(function (x) { return x.a === a; })[0]; if (p.b !== b) { fautes++; [a, b].forEach(function (k) { R[k].classList.remove('secoue'); void R[k].offsetWidth; R[k].classList.add('secoue'); }); return dit('Ce pont-là ne tient pas. Un indice : ' + p.q.charAt(0).toLowerCase() + p.q.slice(1)); }
      faits[p.id] = 1; [a, b].forEach(function (k) { R[k].disabled = true; R[k].classList.add('reliee'); }); tracer(); feuille(p);
    }
    function feuille(p) {
      var f = el('div', 'feuille surgit'), d = el('div'), im = el('div', 'images deux'), r = el('div', 'choix'), l = melange([[p.r, 1], [p.non, 0]]); met(im, vue(G.idee[p.a].img, G.idee[p.a].branche.coul), vue(G.idee[p.b].img, G.idee[p.b].branche.coul)); met(page, met(f, met(d, im, el('h2', '', p.q), r))); jeu.pont = p.id;
      l.forEach(function (x) { var b = bouton('', x[0], function () {
        if (!x[1]) { b.classList.add('non'); b.disabled = true; return dit('Pas cela. Regarde les deux dessins encore une fois.'); } memo.ponts[p.id] = 1; garder(); r.remove(); var tout = L.every(function (q) { return faits[q.id]; }), s = el('div', 'suite'), m = ''; if (tout) { payer('ponts ' + t, 'trois ponts', 3); m = penser('pont'); }
        met(d, el('p', 'rep surgit', p.dit)); if (m) d.appendChild(el('p', 'rep', m)); d.appendChild(met(s, bouton('gros oui', tout ? 'D’autres ponts' : 'Un autre pont', function () { f.remove(); if (tout) ponts(); else { jeu.pont = ''; dit('Encore un pont !'); } }, S.pont))); if (tout) s.appendChild(bouton('gros', 'Toutes les matières', function () { location.hash = ''; }, S.carte)); document.getElementById('dit').textContent = 'Le pont tient !'; V.dire('Oui ! ' + p.dit + (m ? ' ' + m : ''));
      }); b.dataset.bon = x[1]; r.appendChild(b); });
      document.getElementById('dit').textContent = insec('Bien relié ! Mais pourquoi ?'); V.dire('Bien relié ! Mais pourquoi ? ' + p.q + ' ' + l[0][0] + ' ? Ou bien : ' + l[1][0] + ' ?');
    }
    jeu = { ponts: L, pont: '' }; if (window.ResizeObserver) { var o = new ResizeObserver(function () { tracer(); }); o.observe(z); carteVue = { fin: function () { o.disconnect(); } }; }
    dit('Deux idées de deux matières vont ensemble. Lesquelles ? Relie-les !');
  }

  /* ---------- où l'on va ---------- */
  function route() {
    var h = decodeURIComponent(location.hash.slice(1)), m = /^(construire|papier|escalier)-(\w+)$/.exec(h); V.taire(); relire();
    if (G.carte[h]) carte(G.carte[h]); else if (G.branche[h]) branche(G.branche[h]); else if (G.idee[h]) idee(G.idee[h]); else if (h === 'ponts') ponts(); else if (m && m[1] === 'escalier' && G.escalier[m[2]]) escalier(G.escalier[m[2]]); else if (m && m[1] !== 'escalier' && G.carte[m[2]]) (m[1] === 'papier' ? papier : construire)(G.carte[m[2]]); else accueil();
    ici = h;
  }
  addEventListener('hashchange', function () { route(); titre.focus({ preventScroll: true }); }); addEventListener('pageshow', function (e) { if (e.persisted) route(); });
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && ici) retour.click(); });
  window.GrandesCartes = { etat: function () { return { ecran: document.body.dataset.ecran, ici: ici, jeu: jeu, memo: memo, petit: petit, on: ON }; } };
  route();
})();
