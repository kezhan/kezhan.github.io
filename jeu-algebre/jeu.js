/* La balance mystère : l'accueil, les missions de quatre énigmes, et la table Z que les ateliers (balance.js, rectangles.js, machine.js) utilisent pour dessiner, parler et gagner.
 * Gardé sur l'appareil : algebre-v1 { 4: { mission: 1 }, 7: { mission: 1 } } (joueurs.js en fait des points, selon la série) ; algebre-v1-journal { muet, n: niveau sans joueur, d: { mission: difficulté } }.
 * Tout est ouvert, rien n'est à finir avant. La carte qui brille suit le niveau (Joueurs.difficulte), jamais affiché. Ce que dit Gramme est toujours écrit dans sa bulle. */
(function () {
  'use strict';
  var A = window.Algebre, M = window.Missions, D = window.Dessins, S = window.Son, J = window.Joueurs, CLE = 'algebre-v1', JOURNAL = 'algebre-v1-journal', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  var $ = function (s, z) { return (z || document).querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { 4: {}, 7: {} }, lu = lire(CLE), jl = lire(JOURNAL), carnet = { muet: jl.muet === true, n: jl.n > 0 && jl.n < 20 ? +jl.n : 5, d: {} };
  M.liste.forEach(function (m) { if (lu[m.serie] && lu[m.serie][m.id] === 1) memo[m.serie][m.id] = 1; var d = jl.d && jl.d[m.id]; if (d >= 0 && d <= 1) carnet.d[m.id] = +d; }); S.muet = carnet.muet;
  function faite(m) { return !!memo[m.serie][m.id]; }
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  document.body.insertAdjacentHTML('afterbegin', D.defs());
  window.Cahier.habiller(document.body, (J && J.possible && J.actif() || {}).age || 8, 'F', 'maths');      // the common style: letters, sizes and paper follow the age

  /* ---------- le niveau ---------- */
  function niveau() { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return n === null || n === undefined ? carnet.n : n; }
  function conseil() { var n = niveau(), l = M.ordre.filter(function (m) { return !faite(m); }); return l.filter(function (m) { return m.niv >= n - 1.6; })[0] || l[l.length - 1] || null; }

  /* ---------- Gramme parle ---------- */
  var dernier = '', humeur = '';
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.gramme(h); } }
  function dit(t, h) { t = t.replace(/^une /, 'Une '); dernier = t; $('#bulle').textContent = insec(t); visage(h || 'content'); S.dire(t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = carnet.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, carnet); boutonSon(); };

  /* ---------- l'accueil ---------- */
  function accueil() {
    quitter(); var ici = conseil(), fait = M.liste.filter(faite).length; document.body.className = 'cahier e-accueil'; document.body.dataset.ecran = 'accueil'; $('#jeu').hidden = true; $('#accueil').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'La balance mystère'; $('#points').innerHTML = ''; if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    $('#accueil').innerHTML = M.ateliers.map(function (a) { return '<div class="partie" style="--ton:' + a.ton + '"><h2>' + a.nom + '</h2><div class="cartes">' + a.missions.map(function (m) { return '<button type="button" class="carte' + (m === ici ? ' ici' : '') + (faite(m) ? ' faite' : '') + '" data-va="' + m.id + '">' + D.icone(m.id) + '<b>' + insec(m.nom) + '</b>' + (faite(m) ? '<span class="etoile" role="img" aria-label="Réussie"></span>' : '') + '</button>'; }).join('') + '</div></div>'; }).join('');
    qsa('[data-va]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; }); scrollTo(0, 0);
    dit(!ici ? 'Tu as fait tous les ateliers ! Choisis celui que tu veux refaire : les énigmes changent à chaque fois.' : fait ? 'Te revoilà ! La carte qui brille est pour toi, mais tu peux choisir celle que tu veux.' : 'Bonjour, je suis Gramme, l’éléphanteau ! J’ai des balances, des boîtes mystère et une drôle de machine. Touche la carte qui brille, ou celle que tu veux.');
  }
  $('#maison').onclick = accueil;

  /* ---------- une mission : quatre énigmes ---------- */
  var m = null, at = null, k = 0, d = 0, vues = [], etats = [], tour = 0, minuteur = 0, fini = false, bals = [], fige = false, prise = null;
  function quitter() { tour++; clearTimeout(minuteur); S.taire(); m = at = null; bals = []; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function ouvrir(id) {
    var y = M.une(id); if (!y) return accueil(); quitter(); m = y; k = 0; vues = []; etats = []; d = faite(m) && carnet.d[id] !== undefined ? carnet.d[id] : Math.max(0, Math.min(0.7, (niveau() - m.niv + 0.4) / 3));
    document.body.className = 'cahier e-jeu a-' + m.atelier.id; document.body.dataset.ecran = id; document.body.style.setProperty('--ton', m.atelier.ton); $('#accueil').hidden = true; $('#jeu').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(m.nom); history.replaceState(null, '', '#' + id); enigme(); scrollTo(0, 0);
  }
  function points() { var z = $('#points'); z.setAttribute('aria-label', 'Énigme ' + Math.min(k + 1, M.N) + ' sur ' + M.N); z.innerHTML = [0, 1, 2, 3].slice(0, M.N).map(function (i) { return '<i class="' + (i < etats.length ? 'fait' : i === k ? 'ici' : '') + '"></i>'; }).join(''); }
  function enigme() {
    tour++; clearTimeout(minuteur); fini = false; bals = []; Z.vider(); var e = A.fabriquer(m.id, d, Math.random, vues); vues.push(e.cle); e.rang = e.type === 'case' ? e.rang : k; document.body.dataset.type = e.type;
    at = window.Ateliers[e.type](e, Z); at.e = e; $('#defaire').hidden = !at.defaire; $('#aide').hidden = false; points(); dit(at.dit);
  }
  function gagner(o) {
    if (fini) return; fini = true; clearTimeout(minuteur); etats.push(!!o.net); if (J && J.resultat) try { J.resultat(!!o.net); } catch (x) { /* sans joueur */ } carnet.n = Math.max(4, Math.min(14, carnet.n + (o.net ? 0.12 : -0.2))); d = Math.max(0, Math.min(1, d + (o.net ? 0.2 : -0.2))); carnet.d[m.id] = Math.round(d * 100) / 100; garder(JOURNAL, carnet);
    points(); S.bruit('juste'); if (o.lignes) { qsa('#cahier .grand').forEach(function (x) { x.classList.remove('grand'); }); var der = $('#cahier .ligne:last-child .eq'), nu = document.createElement('div'); nu.innerHTML = ligne(o.lignes[0]); if (der && der.textContent === nu.querySelector('.eq').textContent) der.parentNode.remove(); $('#cahier').insertAdjacentHTML('beforeend', o.lignes.map(ligne).join('')); bas(); } $('#aide').hidden = $('#defaire').hidden = true; $('#scene').classList.add('gagne'); Z.vider();
    var bout = etats.length >= M.N; if (bout) { var neuve = !faite(m); if (neuve) { memo[m.serie][m.id] = 1; garder(CLE, memo); } else if (J && J.mission) try { J.mission(false, m.serie); } catch (x) { /* sans joueur */ } }
    var b = Z.bouton(bout ? 'Terminer' : 'Énigme suivante', 'un suivant', function () { if (bout) fin(); else { k++; enigme(); } }); Z.rang([b], 'suite'); b.focus({ preventScroll: true }); dit(o.dit + (bout ? ' Touche Terminer.' : ''), 'bravo');
  }
  function fin() {
    var y = m, F = $('#feuille'), suite = conseil(), l = y.atelier.missions, apres = l[l.indexOf(y) + 1]; if (!suite || apres && !faite(apres) && apres.niv <= niveau() + 1.5) suite = apres && apres !== y ? apres : suite; F.hidden = false;
    F.innerHTML = '<div class="carton"><div class="haut">' + D.gramme('bravo') + '<h2>Bravo !</h2></div><p class="idee">' + insec(y.idee) + '</p><p class="loin" hidden>' + insec(y.loin) + '</p><div class="rang" id="fbs"></div><div class="liens">' + y.liens.map(function (q) { return '<a href="' + q[0] + '">' + insec(q[1]) + '</a>'; }).join('') + '</div></div>';
    var z = $('#fbs'), a = Z.bouton(suite ? 'Continuer' : 'Les ateliers', 'un', function () { if (suite) ouvrir(suite.id); else accueil(); }), b = Z.bouton('Plus loin', '', function () { $('.loin').hidden = false; b.hidden = true; dernier = y.loin; S.dire(y.loin); }), c = Z.bouton('Encore', '', function () { ouvrir(y.id); }), r = Z.bouton('Réécouter', '', function () { S.dire(dernier); }); a.id = 'suite'; b.id = 'plusloin'; c.id = 'encore'; [a, b, c, r].forEach(function (q) { z.appendChild(q); }); a.focus({ preventScroll: true });
    dernier = 'Bravo ! ' + y.idee + ' Touche ' + (suite ? 'Continuer' : 'Les ateliers') + '.'; S.dire(dernier);
  }
  $('#aide').onclick = function () { if (at && !fini) { clearTimeout(minuteur); dit(at.aide(), 'content'); } };
  $('#defaire').onclick = function () { if (at && !fini && at.defaire) at.defaire(); };

  /* ---------- le cahier : chaque geste devient une ligne ---------- */
  var BOITE = '<svg class="mini" viewBox="-20 -33 40 36" role="img" aria-label="boîte">' + D.boite('?', 32) + '</svg>', JETON = '<i class="jeton-x">?</i>';
  function html(t) { return t.replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/([0-9])?([xy])(?![a-z²])/g, '$1<em class="$2">$2</em>').replace(/f\(<em class="x">x<\/em>\)/, 'f(x)').replace(/\[(.+?)\]/g, '<span class="case">$1</span>').replace(/□/g, BOITE).replace(/●/g, JETON); }
  function ligne(l) {
    if (l.couples) return l.couples.length ? '<div class="couples">' + l.couples.map(function (c) { var n = function (v) { return String(v).replace('-', '−'); }; return '<span' + (c[2] !== null && c[2] !== c[1] ? ' class="ecart"' : '') + '>' + n(c[0]) + ' → <b>' + n(c[1]) + '</b></span>'; }).join('') + '</div>' : '';
    return '<div class="ligne' + (l.grand ? ' grand' : '') + (l.penche ? ' penche' : '') + (l.ok ? ' ok' : '') + '">' + (l.nom ? '<i class="nom nom-' + l.nom + '">' + l.nom + '</i>' : '') + '<span class="eq">' + (l.t.indexOf('Ma règle') === 0 ? 'Ma règle' + '\u00a0: ' + html(l.t.slice(11)) : html(l.t)) + '</span>' + (l.n ? '<small>' + l.n + '</small>' : '') + '</div>';
  }
  function bas() { var c = $('#cahier'); c.scrollTop = c.scrollHeight; }

  /* ---------- la table des ateliers ---------- */
  var svg = function () { return $('#scene svg'); };
  function bouton(nom, cl, f, dire) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + (cl || ''); b.textContent = insec(nom); if (dire) b.setAttribute('aria-label', dire); b.onclick = f; return b; }
  var Z = {
    bruit: S.bruit, dire: function (t, h) { if (!fini) dit(t, h); }, bouton: bouton, gagne: gagner,
    scene: function (s, l, h) { var z = $('#scene'); z.classList.remove('gagne'); z.innerHTML = '<svg viewBox="0 0 ' + l + ' ' + h + '" role="group" aria-label="' + m.nom + '">' + s + '</svg>'; },
    remplir: function (q, h) { var z = $(q, svg()), a = document.activeElement, f = a && z.contains(a) && a.getAttribute('data-g'); z.innerHTML = h; if (f && (f = z.querySelector('[data-g="' + f + '"]'))) f.focus({ preventScroll: true }); },
    cahier: function (l) { $('#cahier').innerHTML = l.map(ligne).join(''); bas(); },
    // un ressort amorti ramène le fléau à l'angle que donnent les poids
    balance: function (q, y, corde) {
      var g = $(q, svg()), b = { g: g, a: 0, v: 0, cible: 0, pose: function () { D.incliner(g, b.a, y, corde); }, vers: function (a, vite) { b.cible = a; if (vite || VITE || CALME) { b.a = vite && !VITE && !CALME ? a * 0.2 : a; b.v = 0; b.pose(); } }, secouer: function () { if (!VITE && !CALME) b.v = 60; } }; bals.push(b); return b;
    },
    bientot: function (ms, f) { clearTimeout(minuteur); var ici = tour; minuteur = setTimeout(function () { if (ici === tour) f(); }, VITE ? 15 : ms); }, oublier: function () { clearTimeout(minuteur); },
    apres: function (ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? 15 : ms); },
    vider: function () { $('#outils').innerHTML = ''; }, mot: function (t) { var s = document.createElement('span'); s.className = 'mot'; s.textContent = t; return s; },
    rang: function (l, cl) { var r = document.createElement('div'); r.className = 'rang ' + (cl || ''); l.forEach(function (x) { r.appendChild(x); }); $('#outils').appendChild(r); return r; },
    paniers: function (l) { var r = Z.rang([], 'paniers'); l.forEach(function (p) { var b = bouton('', 'panier panier-' + p.c, p.f, p.nom); b.dataset.tire = 'bille'; b.innerHTML = '<svg viewBox="0 0 40 40" aria-hidden="true">' + D.bille(20, 20, 15) + '</svg><b>+ 1</b>'; r.appendChild(b); }); },
    compteur: function (o) {      // − valeur + ; on peut garder le doigt appuyé
      var z = document.createElement('div'), v = o.v, moins, plus, t; z.className = 'compteur' + (o.signe ? ' signe' : ''); z.setAttribute('role', 'group'); z.setAttribute('aria-label', o.nom); z.innerHTML = '<small>' + (o.img ? '<i class="' + o.img + '"></i>' : '') + o.nom + '</small>'; t = document.createElement('output');
      function ecrit() { t.textContent = (o.signe === '×' ? '× ' : o.signe === '+' && v >= 0 ? '+ ' : '') + (v < 0 ? '−' + (o.signe ? ' ' : '') + -v : v); moins.setAttribute('aria-disabled', v <= o.min); plus.setAttribute('aria-disabled', v >= o.max); }
      function pas(s) { var n = Math.max(o.min, Math.min(o.max, v + s)); if (n === v) return; v = n; ecrit(); o.f(v); }
      function fleche(s, nom) { var b = bouton(s < 0 ? '−' : '+', 'pas', function () { if (b.tenu) { b.tenu = false; return; } pas(s); }, nom + ' : ' + o.nom), h = 0, stop = function () { clearInterval(h); clearTimeout(h); }; b.addEventListener('pointerdown', function () { b.tenu = false; stop(); h = setTimeout(function () { h = setInterval(function () { if (!b.isConnected) return stop(); b.tenu = true; pas(s); }, 110); }, 450); }); ['pointerup', 'pointerleave', 'pointercancel'].forEach(function (q) { b.addEventListener(q, stop); }); return b; }
      moins = fleche(-1, 'Un de moins'); plus = fleche(1, 'Un de plus'); z.appendChild(moins); z.appendChild(t); z.appendChild(plus); ecrit(); return z;
    },
    choix: function (l, v, f) { var z = document.createElement('div'); z.className = 'choix'; l.forEach(function (q) { var b = bouton(q[1], 'petit choix-' + (q[0] === '+' ? 'plus' : q[0] === '×' ? 'fois' : q[0]), function () { qsa('button', z).forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); f(q[0]); }, { '+': 'Ajouter', '×': 'Multiplier' }[q[0]]); b.setAttribute('aria-pressed', q[0] === v); z.appendChild(b); }); return z; },
    curseur: function (o) { var l = document.createElement('label'); l.className = 'curseur'; l.innerHTML = '<span>' + insec(o.nom) + '</span><input type="range" min="' + o.min + '" max="' + o.max + '" step="1">'; var r = $('input', l); r.value = o.v; r.setAttribute('aria-label', o.nom); r.oninput = function () { o.f(+r.value); }; return l; },
    reponses: function (l, bon, f) { l = l.map(function (x) { return [Math.random(), x]; }).sort(function (a, b) { return a[0] - b[0]; }).map(function (x) { return x[1]; }); Z.rang(l.map(function (x) { var b = bouton(String(x), 'reponse', function () { if (b.disabled) return; if (x !== bon) { b.classList.add('faux'); b.disabled = true; } f(x === bon, x); }); b.dataset.v = x; return b; }), 'reponses'); }
  };

  /* ---------- toucher ou tirer un objet : le même geste ---------- */
  var zone = $('#scene');
  function toucher(g) { if (at && at.toucher && !fini) at.toucher(g); }
  function voler(genre) { var h = document.createElement('div'); h.className = 'vol'; h.innerHTML = '<svg viewBox="-24 -40 48 48">' + (genre === 'bille' ? D.bille(0, -18, 14) : genre === 'dix' ? D.dix(0, 0, 38, 32) : genre === 'ballon' ? '<ellipse cx="0" cy="-20" rx="14" ry="17" fill="url(#ballon)"' + D.S2 + '/>' : D.boite(genre === 'y' ? 'y' : m.atelier.id === 'boite' ? '?' : 'x', 38)) + '</svg>'; document.body.appendChild(h); return h; }
  document.addEventListener('pointerdown', function (ev) { var g = ev.target.closest && ev.target.closest('[data-tire]'); if (!g || fini || !at) return; prise = { g: g, id: ev.pointerId, x: ev.clientX, y: ev.clientY, h: null }; });
  window.addEventListener('pointermove', function (ev) { var p = prise; if (!p || ev.pointerId !== p.id) return; if (!p.h) { if (Math.hypot(ev.clientX - p.x, ev.clientY - p.y) < 12) return; p.h = voler(p.g.getAttribute('data-tire')); } p.h.style.transform = 'translate(' + (ev.clientX - 28) + 'px,' + (ev.clientY - 40) + 'px)'; });
  function lacher(ev) {
    var p = prise; prise = null; if (!p || !p.h) return; p.h.remove(); if (ev.type !== 'pointerup') return; fige = true; setTimeout(function () { fige = false; }, 60); var t = $('#table').getBoundingClientRect(), dedans = ev.clientX > t.left && ev.clientX < t.right && ev.clientY > t.top && ev.clientY < t.bottom;
    if (p.g.classList.contains('panier')) { if (dedans) p.g.onclick(); } else if (Math.hypot(ev.clientX - p.x, ev.clientY - p.y) > 40) toucher(p.g.getAttribute('data-g'));
  }
  window.addEventListener('pointerup', lacher); window.addEventListener('pointercancel', lacher);
  document.addEventListener('click', function (ev) { if (fige && ev.target.closest('[data-tire]')) { ev.stopPropagation(); ev.preventDefault(); } }, true);
  zone.addEventListener('click', function (ev) { var g = ev.target.closest('[data-g]'); if (g) toucher(g.getAttribute('data-g')); });
  zone.addEventListener('keydown', function (ev) { var g = ev.target.closest('[data-g]'); if (g && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); toucher(g.getAttribute('data-g')); } });

  var avant = 0;
  function image(t) {
    requestAnimationFrame(image); var dt = Math.min(0.033, (t - avant) / 1000 || 0); avant = t; if (document.hidden) return;
    bals.forEach(function (b) { if (Math.abs(b.a - b.cible) < 0.02 && Math.abs(b.v) < 0.05) return; b.v += ((b.cible - b.a) * 55 - b.v * 5.2) * dt; b.a = Math.max(-17, Math.min(17, b.a + b.v * dt)); b.pose(); });
  }
  window.addEventListener('hashchange', function () { var i = location.hash.slice(1); if (i && (!m || m.id !== i)) ouvrir(i); });
  window.Jeu = { ouvrir: ouvrir, accueil: accueil, conseil: conseil, etat: function () { return { id: m && m.id, k: k, n: etats.length, etats: etats.slice(), d: d, fini: fini, type: at && at.e.type, e: at && at.e, at: at && at.etat(), faits: M.liste.filter(faite).map(function (x) { return x.id; }), feuille: !$('#feuille').hidden }; } };
  if (M.une(location.hash.slice(1))) ouvrir(location.hash.slice(1)); else accueil(); requestAnimationFrame(image);
})();
