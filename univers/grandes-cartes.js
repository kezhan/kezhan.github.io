/* « Les grandes cartes ». Trois temps, toujours les mêmes : voir l'ensemble (une carte), relier (les ponts), approfondir (« Et pourquoi ? »). Puis on refait la carte soi-même.
 * Les textes : grandes-cartes-liste.js ; les images : grandes-cartes-images.js ; le tracé d'une carte : grande-carte.js, que d'autres jeux peuvent reprendre.
 * L'adresse dit où l'on est : #geo (une carte), #geo.afrique (une branche), #geo.mali (une idée), #ponts, #construire-geo, #papier-geo.
 * Gardé sur l'appareil : grandes-cartes-v1 { idees: { id: 1 }, ponts: { id: 1 }, faites: { carte: 1 }, papier: { carte: branches retrouvées } }. Une idée déjà connue ailleurs s'allume aussi (connues.js).
 * Les points, une seule fois chacun, par Joueurs.recompenser : une branche ouverte en entier, une planche de ponts, une carte reconstruite. Le papier n'en donne pas : l'enfant se corrige lui-même, sans rien à gagner à tricher.
 * Tout est ouvert. Une erreur ne coûte rien. La photo de la feuille ne quitte pas la page : elle n'est ni envoyée ni gardée. */
(function () {
  'use strict';
  var G = window.GRANDES_CARTES, I = window.IMAGES_CARTES, J = window.Joueurs, V = window.VOIX, CLE = 'grandes-cartes-v1', page = document.getElementById('page'), bas = document.getElementById('bas'), titre = document.getElementById('titre'), retour = document.getElementById('retour');
  function objet(x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; }
  var lu = {}; try { lu = objet(JSON.parse(localStorage.getItem(CLE))); } catch (e) { /* sans mémoire */ }
  var memo = { idees: objet(lu.idees), ponts: objet(lu.ponts), faites: objet(lu.faites), papier: objet(lu.papier) }, ON = {}, ici = {}, carteVue = null, jeu = null, phrase = 0;
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); } catch (e) { /* on joue sans mémoire */ } }
  var N = (function () { try { var d = J && J.actif() && J.difficulte ? J.difficulte() : null; return d === null || isNaN(d) ? 7 : +d; } catch (e) { return 7; } })(), petit = N < 6.5, grand = N >= 9;
  function insec(t) { return String(t).replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/(\d) (?=\d{3})/g, '$1\u00a0'); }
  function el(b, c, t) { var e = document.createElement(b); if (c) e.className = c; if (t != null) e.textContent = insec(t); return e; }
  function bouton(c, t, f, icone) { var b = el('button', c, t); b.type = 'button'; if (icone) b.insertAdjacentHTML('afterbegin', icone); b.onclick = f; return b; }
  function met(z) { for (var i = 1; i < arguments.length; i++) if (arguments[i]) z.appendChild(arguments[i]); return z; }
  function melange(l) { l = l.slice(); for (var i = l.length - 1; i > 0; i--) { var j = Math.floor(Math.random() * (i + 1)), t = l[i]; l[i] = l[j]; l[j] = t; } return l; }
  function vue(k, c) { var v = el('span', 'vue'); if (c) v.style.setProperty('--c', c); v.innerHTML = I.de(k); if (v.querySelector('.plat')) v.classList.add('plate'); return v; }
  function signe(d) { return '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="' + d + '"/></svg>'; }
  var S = { pont: signe('M2 18h20M4 18v-6M20 18v-6M4 12q8-9 16 0M9 18v-8M15 18v-8'), mains: signe('M12 3v6M12 15v6M4 6l5 4M20 6l-5 4M4 18l5-4M20 18l-5-4M12 9a3 3 0 1 0 0 6 3 3 0 0 0 0-6'), crayon: signe('M4 20l1-5L16 4l4 4L9 19zM13 7l4 4'), jouer: signe('M7 4l13 8-13 8z'), creuser: signe('M12 3v15M5 12l7 7 7-7'), carte: signe('M3 6l6-2 6 2 6-2v14l-6 2-6-2-6 2zM9 4v14M15 6v14'), etoile: signe('M12 3l2.600 5.600 6 .7-4.500 4.100 1.200 6L12 16.400l-5.300 3 1.200-6L3.400 9.300l6-.7z'), photo: signe('M3 8h4l2-3h6l2 3h4v11H3zM12 10a3.500 3.500 0 1 0 0 7 3.500 3.500 0 0 0 0-7') };

  /* ---------- dire, payer, allumer ---------- */
  function dit(t, aussi) { document.getElementById('dit').textContent = insec(t); V.dire(t + (aussi ? ' ' + aussi : '')); }
  function payer(quoi, motif, n) { try { var j = J && J.actif(); if (j && J.recompenser) return J.recompenser(j.id, 'univers', 'grandes-cartes ' + quoi, 'Les grandes cartes : ' + motif, n); } catch (e) { /* sans joueur */ } return null; }
  function relire() {
    var e = {}, v = {}, liens = {}; Object.keys(G.idee).forEach(function (k) { var i = G.idee[k], x = G.etoile(i); if (x[0] === 'j' && i.lien.indexOf('#') > 0) return; e[x] = { sorte: x[0] === 'j' ? 'jeu' : x[0] === 's' ? 'savoir' : 'autre' }; v[x] = []; (liens[x] = liens[x] || []).push(k); });
    ON = {}; try { var c = window.CONNUES({ etoiles: e, voisins: v }).on; Object.keys(c).forEach(function (x) { (liens[x] || []).forEach(function (k) { ON[k] = 1; }); }); } catch (x) { /* sans le reste de la mémoire */ }
    Object.keys(memo.idees).forEach(function (k) { if (memo.idees[k]) ON[k] = 1; });
  }
  function part(b) { return b.idees.filter(function (i) { return ON[i.id]; }).length / b.idees.length; }
  // la façon de penser a un nom : une phrase de temps en temps, jamais pour les plus jeunes
  var PENSER = { branche: ['Tu as regardé l’ensemble avant le détail. Fais pareil avec un livre : d’abord les titres.', 'Tu as demandé pourquoi deux fois de suite. C’est comme cela qu’on creuse.', 'Tu sais toujours où tu es sur la carte. Un détail se retient mieux quand il a sa place.'], pont: ['Relier deux idées, c’est les retenir toutes les deux.', 'Quand tu apprends une chose, demande-toi : à quoi ressemble-t-elle ?'], construire: ['Tu as rangé avant d’apprendre par cœur : peu de boîtes, chacune avec son nom.', 'Refaire la carte soi-même, c’est le meilleur moyen de la garder.'] };
  function penser(k) { if (petit) return ''; phrase++; return phrase % 2 ? PENSER[k][Math.floor(phrase / 2) % PENSER[k].length] : ''; }

  function ecran(nom, t, monte, dire) {
    if (carteVue) { carteVue.fin(); carteVue = null; } jeu = null; page.textContent = ''; bas.textContent = ''; document.body.dataset.ecran = nom; titre.textContent = insec(t); retour.href = monte === null ? '../jeux/' : monte ? '#' + monte : '#'; retour.setAttribute('aria-label', monte === null ? 'Retour aux jeux' : monte && monte.indexOf('.') > 0 ? 'Revenir à la branche' : monte ? 'Revenir à la carte' : 'Toutes les cartes'); page.scrollTop = 0;
  }
  function noeud(b, ou) { return { id: b.id, nom: b.nom, html: I.de(b.img), coul: b.coul, coeur: b.coeur, part: part(b), ici: ou === b.id }; }
  function coeurs(c) { return c.coeurs.map(function (x) { return { nom: x[0], html: I.de(x[1]), coul: x[2] }; }); }

  /* ---------- 1. l'entrée : huit cartes, toutes visibles ---------- */
  function accueil() {
    ecran('accueil', 'Les grandes cartes', null); var z = el('div', 'accueil');
    G.cartes.forEach(function (c) {
      var b = bouton('tuile', '', function () { location.hash = c.id; }), v = el('span', 'vues' + (c.coeurs.length > 1 ? ' deux' : '')), p = el('span', 'points'); b.dataset.id = c.id; b.style.setProperty('--c', c.coeurs[0][2]);
      c.coeurs.forEach(function (x) { var w = vue(x[1]); w.style.setProperty('--k', x[2]); v.appendChild(w); }); c.branches.forEach(function (x) { var i = el('i'); i.style.setProperty('--k', x.coul); i.style.setProperty('--part', part(x)); p.appendChild(i); }); met(z, met(b, v, el('b', '', c.titre), p));
    });
    page.appendChild(z); var n = G.ponts.filter(function (p) { return memo.ponts[p.id]; }).length;
    met(bas, bouton('gros oui', 'Relier les cartes', function () { location.hash = 'ponts'; }, S.pont), lienVers('gros', 'Tout l’univers', './', S.etoile));
    dit('D’abord l’ensemble, ensuite le détail. Choisis une carte !', n ? 'Tu as construit ' + (n > 1 ? n + ' ponts.' : 'un pont.') : 'Ou construis un pont entre deux cartes.');
  }
  function lienVers(c, t, h, icone) { var a = el('a', c, t); a.href = h; if (icone) a.insertAdjacentHTML('afterbegin', icone); return a; }

  /* ---------- 2. une carte ---------- */
  function carte(c) {
    ecran('carte', c.titre, ''); var suivante = c.branches.filter(function (b) { return part(b) < 1; })[0];
    function plus() { dit(c.plus[1]); }
    carteVue = window.GrandeCarte(page, { forme: c.forme, coeurs: coeurs(c), branches: c.branches.map(function (b) { return noeud(b, suivante && suivante.id); }), toucher: function (id) { location.hash = id; }, coeur: plus });
    page.querySelectorAll('[data-terre]').forEach(function (p) { p.addEventListener('click', function (e) { var b = c.branches.filter(function (x) { return x.nom === p.dataset.terre; })[0]; if (b) { e.stopPropagation(); location.hash = b.id; } }); });
    met(bas, bouton('gros', c.plus[0], plus), bouton('gros oui', memo.faites[c.id] ? 'La reconstruire' : 'La construire', function () { location.hash = 'construire-' + c.id; }, S.mains)); if (memo.faites[c.id]) bas.appendChild(bouton('gros', 'De mémoire', function () { location.hash = 'papier-' + c.id; }, S.crayon));
    dit(suivante ? c.dit : 'Toute la carte est allumée ! Sais-tu la refaire toi-même ?');
  }

  /* ---------- une branche : le même dessin, un cran plus près ---------- */
  function branche(b) {
    ecran('branche', b.nom, b.carte.id); var i0 = b.idees.filter(function (i) { return !ON[i.id]; })[0];
    carteVue = window.GrandeCarte(page, { forme: 'etoile', coeurs: [{ nom: b.nom, html: I.de(b.img), coul: b.coul }], branches: b.idees.map(function (i) { return { id: i.id, nom: i.nom, html: I.de(i.img), coul: b.coul, part: ON[i.id] ? 1 : 0, ici: i === i0 }; }), toucher: function (id) { location.hash = id; }, coeur: function () { location.hash = b.carte.id; } });
    met(bas, bouton('gros', 'Revenir à la carte', function () { location.hash = b.carte.id; }, S.carte)); dit(b.dit);
  }

  /* ---------- 3. une idée, puis « Et pourquoi ? » ---------- */
  // deux « et pourquoi ? » allument l'idée ; dès 9 ans il y en a parfois un troisième, pour le plaisir d'aller plus loin
  function idee(i) {
    var c = i.branche.coul, z = el('div', 'idee'), im = el('div', 'images'), d = el('div', 'creuse'), k = 0, pq = grand ? i.pq : i.pq.slice(0, 2), qui = I.credit(i.img), vu = met(el('div', 'tableau'), im); ecran('idee', i.nom, i.branche.id); z.style.setProperty('--c', c);
    im.appendChild(vue(i.img)); if (i.pays && i.img !== 'g:' + i.pays) { im.appendChild(vue('g:' + i.pays)); im.classList.add('deux'); } if (qui) { var a = lienVers('credit', 'Image : ' + qui[0] + ', ' + qui[1], qui[2]); a.target = '_blank'; a.rel = 'noopener'; vu.appendChild(a); } met(page, met(z, vu, d));
    function pas() { var p = el('div', 'pas'); p.setAttribute('aria-hidden', 'true'); pq.forEach(function (x, n) { p.appendChild(el('i', n < k ? 'fait' : n === k ? 'la' : '')); }); return p; }
    function question(avant) {
      var q = pq[k], r = el('div', q.non ? 'choix' : 'suite'), faute = 0; d.textContent = ''; met(d, pas(), el('h2', 'surgit', q.q), r); jeu = { id: i.id, k: k, bon: q.r, non: q.non };
      if (q.non) { var l = melange([[q.r, 1], [q.non, 0]]); l.forEach(function (x) { var b = bouton('', x[0], function () { if (x[1]) return reponse(true); b.classList.add('non'); b.disabled = true; faute++; V.dire('Pas cette fois. Alors, c’est l’autre ! Touche-la.'); }); b.dataset.bon = x[1]; r.appendChild(b); }); V.dire((avant ? avant + ' ' : '') + q.q + ' ' + l[0][0].replace(/[.!]$/, '') + ' ? Ou bien : ' + l[1][0].replace(/[.!]$/, '') + ' ?'); }
      else { r.appendChild(bouton('gros oui', 'J’ai mon idée : voir', function () { reponse(false); }, S.creuser)); V.dire(q.q + ' Dis ton idée tout haut, puis regarde.'); }
    }
    function reponse(choisi) {
      var q = pq[k], s = el('div', 'suite'), fini, neuf, B = i.branche; k++; fini = k >= pq.length; d.textContent = ''; met(d, pas(), el('h2', '', q.q), el('p', 'rep surgit', q.r), s); jeu = { id: i.id, k: k, reponse: 1 };
      if (k >= (petit ? 1 : 2) && !memo.idees[i.id]) { memo.idees[i.id] = 1; neuf = 1; garder(); relire(); }
      if (!fini) s.appendChild(bouton('gros oui', 'Et pourquoi ?', function () { question(); }, S.creuser)); s.appendChild(lienVers('gros' + (fini ? ' oui' : ''), 'J’essaie', i.lien, S.jouer));
      if (fini) s.appendChild(bouton('gros', 'La branche', function () { location.hash = B.id; }, S.carte)); if (fini && !petit) s.appendChild(lienVers('src', 'Ses voisines', './#' + G.etoile(i)));
      if (q.src) { var a = lienVers('src', 'La source', q.src); a.target = '_blank'; a.rel = 'noopener'; s.appendChild(a); }
      var t = (choisi ? 'Oui ! ' : '') + q.r; if (neuf && B.idees.every(function (x) { return memo.idees[x.id]; })) { payer('branche ' + B.id, B.nom, 3); t += ' La branche « ' + B.nom + ' » est toute allumée !'; var m = penser('branche'); if (m) { d.insertBefore(el('p', 'rep', m), s); t += ' ' + m; } } V.dire(t);
    }
    document.getElementById('dit').textContent = insec(i.dit); question(i.dit);
  }

  /* ---------- faire glisser, ou toucher : les deux marchent. tenir(e, bouge, lache) ---------- */
  function suivre(e, b, bouge, lache) {
    var x0 = e.clientX, y0 = e.clientY, tire = false; function m(v) { if (v.pointerId !== e.pointerId) return; if (!tire && Math.hypot(v.clientX - x0, v.clientY - y0) < 9) return; tire = true; bouge(v.clientX - x0, v.clientY - y0, v); }
    function f(v) { if (v.pointerId !== e.pointerId) return; removeEventListener('pointermove', m); removeEventListener('pointerup', f); removeEventListener('pointercancel', f); lache(tire && v.type === 'pointerup' ? document.elementFromPoint(v.clientX, v.clientY) : null, tire); }
    addEventListener('pointermove', m); addEventListener('pointerup', f); addEventListener('pointercancel', f);
  }

  /* ---------- 4. construire : la carte s'est vidée ---------- */
  function construire(c) {
    ecran('construire', c.titre, c.id); var z = el('div', 'construire'), lieu = el('div', 'carte'), P = el('div', 'piece'), ordre = c.forme === 'ruban', l, n = 0, rate = 0, fautes = 0; page.appendChild(met(z, lieu, P));
    var L = c.branches.map(function (b) { return ordre ? { id: b.id, nom: '?', html: '?', coul: '#a9b2c8', coeur: b.coeur } : { id: b.id, nom: b.nom, html: I.de(b.img), coul: b.coul, coeur: b.coeur }; }); carteVue = window.GrandeCarte(lieu, { forme: c.forme, coeurs: coeurs(c), branches: L, toucher: poser });
    if (ordre) c.branches.forEach(function (b, i) { var e = carteVue.noeud(b.id); e.classList.add('vide'); e.setAttribute('aria-label', 'La place ' + (i + 1)); });
    function idees() { ordre = false; n = 0; l = melange([].concat.apply([], c.branches.map(function (b) { return melange(b.idees).slice(0, petit || c.branches.length > 5 ? 1 : 2); }))); }
    if (ordre) { do { l = melange(c.branches); } while (l[0] === c.branches[0]); } else idees();
    function cible() { return ordre ? l[n].id : l[n].branche.id; }
    function montrer(avant) { rate = 0; var x = l[n]; P.textContent = ''; P.style.transform = ''; met(P, vue(x.img), el('span', '', x.nom)); jeu = { cible: cible(), n: n, sur: l.length }; dit(ordre ? '« ' + x.nom + ' » : où, sur le ruban ? Le plus ancien est au début.' : (n ? '' : 'La carte s’est vidée ! ') + '« ' + x.nom + ' » : sur quelle branche ?'); if (avant) V.dire(avant + ' « ' + x.nom + ' », c’est où ?'); }
    function poser(id) {
      if (!l || n >= l.length) return; var e = carteVue.noeud(id), x = l[n];
      if (id !== cible()) { rate++; fautes++; e.classList.remove('non-la'); void e.offsetWidth; e.classList.add('non-la'); if (rate > 1) carteVue.noeud(cible()).classList.add('aide'); return dit(x.dit + ' ' + (rate > 1 ? 'Regarde ce qui brille.' : 'Alors, où ?')); }
      e.classList.remove('aide');
      if (ordre) { e.classList.remove('vide'); e.style.setProperty('--c', x.coul); e.querySelector('.gc-dessin').innerHTML = I.de(x.img); e.querySelector('.gc-nom').textContent = x.nom; e.setAttribute('aria-label', x.nom); L.forEach(function (y) { if (y.id === id) y.coul = x.coul; }); carteVue.placer(); }
      else { var q = e.querySelector('.poses') || e.firstChild.appendChild(el('span', 'poses')), s = el('span'); s.innerHTML = I.de(x.img); q.appendChild(s); }
      n++; if (n < l.length) return montrer('Oui !'); if (ordre) { idees(); return montrer('Le ruban est dans l’ordre ! Maintenant, les idées.'); } fini();
    }
    function fini() {
      jeu = { fini: 1 }; P.remove(); z.style.gridTemplate = 'minmax(0, 1fr) / minmax(0, 1fr)'; lieu.style.gridArea = '1 / 1'; memo.faites[c.id] = 1; garder(); payer('construire ' + c.id, c.titre + ', reconstruite', 3); var m = penser('construire');
      met(bas, bouton('gros oui', 'De mémoire, sur papier', function () { location.hash = 'papier-' + c.id; }, S.crayon), bouton('gros', 'La carte', function () { location.hash = c.id; }, S.carte)); dit((fautes ? 'Ta carte est refaite !' : 'Ta carte est refaite, sans une erreur !') + (m ? ' ' + m : ''));
    }
    P.addEventListener('pointerdown', function (e) { e.preventDefault(); suivre(e, P, function (dx, dy) { P.classList.add('tenue'); P.style.transform = 'translate(' + dx + 'px,' + dy + 'px) scale(.8)'; }, function (sur) { P.classList.remove('tenue'); P.style.transform = ''; var b = sur && sur.closest && sur.closest('.gc-branche'); if (b) poser(b.dataset.id); }); });
    montrer();
  }

  /* ---------- 5. de mémoire, sur papier, puis on compare ---------- */
  function papier(c) {
    ecran('papier', c.titre, c.id); var z = el('div', 'papier'), i = el('input'), r = el('label', 'gros', 'Photo de ma feuille'); i.type = 'file'; i.accept = 'image/*'; i.setAttribute('capture', 'environment'); i.id = 'photo'; r.htmlFor = 'photo'; r.insertAdjacentHTML('afterbegin', S.photo);
    z.innerHTML = '<svg class="main" viewBox="0 0 330 220" aria-hidden="true"><path d="M26 14H304V206H26Z" fill="#fff" stroke="#1d2342" stroke-width="4" stroke-linejoin="round"/><g fill="none" stroke-width="7" stroke-linecap="round"><path stroke="#e2643b" d="M165 110Q120 92 84 60"/><path stroke="#2f9d63" d="M165 110Q212 90 246 58"/><path stroke="#2f8fd0" d="M165 110Q124 138 88 164"/><path stroke="#8a5bd0" stroke-dasharray="2 13" d="M165 110Q206 132 232 150"/></g><g fill="#fff" stroke="#1d2342" stroke-width="4"><circle cx="165" cy="110" r="27"/><circle cx="78" cy="56" r="18"/><circle cx="252" cy="54" r="18"/><circle cx="82" cy="168" r="18"/></g><path d="M236 154 246 134 296 84Q306 78 312 86 318 94 311 101L260 150Z" fill="#ffc62e" stroke="#1d2342" stroke-width="4" stroke-linejoin="round"/><path d="M236 154 240 145 246 151Z" fill="#1d2342"/></svg>';
    i.onchange = function () { if (i.files && i.files[0]) comparer(c, URL.createObjectURL(i.files[0])); }; page.appendChild(z); met(bas, bouton('gros oui', 'J’ai fini : comparer', function () { comparer(c, ''); }, S.carte), i, r);
    dit('Prends une feuille. Le sujet au milieu, puis ses branches, de mémoire. Un petit dessin suffit.');
  }
  function comparer(c, photo) {
    ecran('comparer', c.titre, c.id); var z = el('div', 'comparer' + (photo ? ' avec' : '')), lieu = el('div', 'carte'), mis = {}; if (photo) { var im = el('img', 'photo'); im.src = photo; im.alt = 'Ta feuille'; im.onload = function () { URL.revokeObjectURL(photo); }; z.appendChild(im); } page.appendChild(met(z, lieu));
    carteVue = window.GrandeCarte(lieu, { forme: c.forme, coeurs: coeurs(c), branches: c.branches.map(function (b) { var x = noeud(b); x.part = 0; return x; }), toucher: function (id, b) { if (mis[id]) delete mis[id]; else mis[id] = 1; b.classList.toggle('oubli', !mis[id]); b.setAttribute('aria-pressed', String(!!mis[id])); } });
    c.branches.forEach(function (b) { var e = carteVue.noeud(b.id); e.classList.add('oubli'); e.setAttribute('aria-pressed', 'false'); });
    met(bas, bouton('gros oui', 'Voilà', function () {
      var k = Object.keys(mis).length, n = c.branches.length, o = c.branches.filter(function (b) { return !mis[b.id]; }), avant = memo.papier[c.id] || 0; memo.papier[c.id] = Math.max(k, avant); garder(); bas.textContent = ''; jeu = { fini: 1, k: k };
      if (o.length) bas.appendChild(bouton('gros oui', 'Revoir « ' + o[0].nom + ' »', function () { location.hash = o[0].id; })); met(bas, bouton('gros', 'La carte', function () { location.hash = c.id; }, S.carte));
      dit(k === n ? 'Toutes les branches ! La carte est dans ta tête.' : 'Tu en avais ' + k + ' sur ' + n + '. ' + (avant && k > avant ? 'C’est plus que la dernière fois ! ' : '') + 'Recommence demain, sans regarder : il en viendra d’autres.');
    }, S.etoile)); dit('Voici la carte. Touche les branches que tu avais trouvées.');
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
        met(d, el('p', 'rep surgit', p.dit)); if (m) d.appendChild(el('p', 'rep', m)); d.appendChild(met(s, bouton('gros oui', tout ? 'D’autres ponts' : 'Un autre pont', function () { f.remove(); if (tout) ponts(); else { jeu.pont = ''; dit('Encore un pont !'); } }, S.pont))); if (tout) s.appendChild(bouton('gros', 'Les cartes', function () { location.hash = ''; }, S.carte)); document.getElementById('dit').textContent = 'Le pont tient !'; V.dire('Oui ! ' + p.dit + (m ? ' ' + m : ''));
      }); b.dataset.bon = x[1]; r.appendChild(b); });
      document.getElementById('dit').textContent = insec('Bien relié ! Mais pourquoi ?'); V.dire('Bien relié ! Mais pourquoi ? ' + p.q + ' ' + l[0][0] + ' ? Ou bien : ' + l[1][0] + ' ?');
    }
    jeu = { ponts: L, pont: '' }; if (window.ResizeObserver) { var o = new ResizeObserver(function () { tracer(); }); o.observe(z); carteVue = { fin: function () { o.disconnect(); } }; }
    dit('Deux idées de deux cartes vont ensemble. Lesquelles ? Relie-les !');
  }

  /* ---------- où l'on va ---------- */
  function route() {
    var h = decodeURIComponent(location.hash.slice(1)), m = /^(construire|papier)-(\w+)$/.exec(h); V.taire(); relire();
    if (G.carte[h]) carte(G.carte[h]); else if (G.branche[h]) branche(G.branche[h]); else if (G.idee[h]) idee(G.idee[h]); else if (h === 'ponts') ponts(); else if (m && G.carte[m[2]]) (m[1] === 'papier' ? papier : construire)(G.carte[m[2]]); else accueil();
    ici = h;
  }
  addEventListener('hashchange', function () { route(); titre.focus({ preventScroll: true }); }); addEventListener('pageshow', function (e) { if (e.persisted) route(); });
  document.addEventListener('keydown', function (e) { if (e.key === 'Escape' && ici) retour.click(); });
  window.GrandesCartes = { etat: function () { return { ecran: document.body.dataset.ecran, ici: ici, jeu: jeu, memo: memo, petit: petit, on: ON }; } };
  route();
})();
