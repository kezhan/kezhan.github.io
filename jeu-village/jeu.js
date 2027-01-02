/* Le village qui décide : l'accueil (la carte du village) et une situation à la fois. Les situations sont dans situations.js, les comptes dans compte.js, les dessins dans dessins.js, la voix dans voix.js. Même mécanique que jeu-enquetes, avec des pièces à glisser en plus.
 * Gardé sur l'appareil : village-v1 { faits: { situation: 1 }, petits: { situation faite en ★ : 1 } } (joueurs.js en fait des points) ; village-v1-journal { muet }.
 * Tout est ouvert. Ce qui brille suit le niveau (Joueurs.difficulte), jamais affiché. La voix lit la bulle, puis les réponses proposées.
 * Une pièce se glisse ; ou bien on la touche, puis on touche l'endroit ; ou bien Entrée, deux fois. Mal posée, elle revient avec un conseil : ni tort, ni point. Un pari non plus. Une question ratée revient à la fin. */
(function () {
  'use strict';
  var P = window.Compte, D = window.Dessins, S = window.Son, V = window.Village, Q = window.Petits, J = window.Joueurs, CLE = 'village-v1', JOURNAL = 'village-v1-journal', VITE = /[?&]presse/.test(location.search), CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches, graine = /[?&]graine=(\d+)/.exec(location.search);
  if (graine) P.source = P.alea(+graine[1]);      // pour les essais : mêmes tirages à chaque fois
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); }, insec = D.insec;
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { faits: {}, petits: {} }, lu = lire(CLE); V.liste.forEach(function (x) { if (lu.faits && lu.faits[x.id] === 1) memo.faits[x.id] = 1; if (Q.liste[x.id] && lu.petits && lu.petits[x.id] === 1) memo.petits[x.id] = 1; }); S.muet = lire(JOURNAL).muet === true;
  function dire(v, e) { return typeof v === 'function' ? v(e) : v; }
  function niveau() { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return n === undefined ? null : n; }
  document.body.insertAdjacentHTML('afterbegin', D.defs());
  window.Cahier.habiller(document.body, (window.Joueurs && Joueurs.possible && Joueurs.actif() || {}).age || 8, 'F', 'vivre');      // the common style: letters, sizes and inks follow the age

  /* ---------- Olive parle ---------- */
  var dernier = '', humeur = '', aide = false;      // aide : la bulle montre un conseil, pas la consigne
  function visage(h) { if (h !== humeur) { humeur = h; $('#ami').innerHTML = D.olive(h); } }
  function dit(t, h, plus) { dernier = t + (plus ? ' ' + plus : ''); aide = false; $('#bulle').textContent = insec(t); visage(h || 'content'); S.dire(dernier); }
  $('#redire').onclick = function () { if (aide && x && !verrou && etape()) dit(consigne(), etape().si ? 'content' : 'cherche', aussi()); else S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, { muet: S.muet }); boutonSon(); };

  /* ---------- l'accueil : la carte du village ---------- */
  // « Range la carte » reprend tout : elle ne brille qu'après cinq situations
  // la marche ★ : sans lire, sans nombre ; le niveau la propose, un bouton la met et l'enlève
  var petit = (function () { var n = niveau(); return n !== null && (n < 5 || n < 6 && Object.keys(memo.petits).length < Object.keys(Q.liste).length); })();
  function faites() { return petit ? memo.petits : memo.faits; }
  $('#etoile').onclick = function () { petit = !petit; S.bruit('pose'); accueil(); };
  function conseil() {
    if (petit) return V.liste.filter(function (x) { return Q.liste[x.id] && !memo.petits[x.id]; })[0] || null;
    var n = niveau(), t = V.liste.filter(function (x) { return !memo.faits[x.id]; }), l = t.filter(function (x) { return x.lieu < 5; }), c = t.filter(function (x) { return x.lieu === 5; })[0]; if (c && (!l.length || V.liste.length - t.length === 5)) return c; if (n === null || !l.length) return l[0] || null;
    l.sort(function (a, b) { return a.niv - b.niv || V.liste.indexOf(a) - V.liste.indexOf(b); }); var m = l[l.length - 1].niv; return l.filter(function (x) { return x.niv >= Math.min(m, n >= 10.5 ? 10 : n - 2); })[0];
  }
  var lieu = 0;
  function du(i) { return V.liste.filter(function (x) { return x.lieu === i; }); }
  function plan(ici) {
    var s = D.dehors(66) + V.LIEUX.map(function (q) { return D.t('M180 168Q' + (q.x + 180) / 2 + ' ' + (q.y + 20) + ' ' + q.x + ' ' + (q.y + 4), 15, '#e9cf9c'); }).join('') + D.p('M-20 268Q40 236 128 262T200 330H-20Z', 'url(#vEau)') + D.arbre(28, 176, 0.6) + D.arbre(334, 188, 0.6) + D.arbre(226, 94, 0.5) + D.arbre(128, 92, 0.45);
    s += V.LIEUX.map(function (q, i) {
      var l = du(i), mis = i === lieu, z = [0.86, 0.74, 0.86, 0.9, 0.92][i];
      return '<g data-l="' + i + '" role="button" tabindex="0" aria-pressed="' + mis + '" aria-label="' + insec(q.nom + '. ' + q.dit) + '">' + D.r(q.x - 62, q.y - 74, 124, 116, 18, '#fff', ' fill-opacity="' + (mis ? 0.55 : 0) + '"' + (mis ? ' stroke="' + q.ton + '" stroke-width="4"' : '')) +
        (ici && ici.lieu === i ? D.c(q.x, q.y - 24, 56, 'url(#vHalo)', ' class="clin"') : '') + D.a(q.x, q.y, D.LIEUX[q.id](), z) + D.r(q.x - 52, q.y + 3, 104, 24, 12, mis ? q.ton : '#fffaf0', D.S2) + D.x(q.x, q.y + 21, 16, q.nom, mis ? ' fill="#fff" stroke="#1d2440" stroke-width="3" paint-order="stroke"' : '') +
        l.map(function (y, k) { return D.c(q.x + (k - (l.length - 1) / 2) * 15, q.y + 35, 5, faites()[y.id] ? '#ffc445' : '#fff', D.S2); }).join('') + '</g>';
    }).join('');
    return '<svg viewBox="0 0 360 300" role="group" aria-label="Le village">' + s + '</svg>';
  }
  function cartes(ici) {
    var q = V.LIEUX[lieu];
    return '<h2 style="--ton:' + q.ton + '">' + insec(q.dit) + '</h2><div class="cartes">' + du(lieu).concat(du(5)).map(function (x) { return '<button type="button" class="carte' + (x === ici ? ' ici' : '') + (faites()[x.id] ? ' faite' : '') + (x.lieu === 5 ? ' tout' : '') + (petit && !Q.liste[x.id] ? ' plustard' : '') + '" style="--ton:' + (x.lieu === 5 ? '#ffc445' : q.ton) + '" data-va="' + x.id + '"><svg viewBox="-40 -36 80 72" class="icone" aria-hidden="true">' + x.ico() + '</svg><b>' + insec(x.titre) + '</b>' + (faites()[x.id] ? '<span class="etoile" role="img" aria-label="Réussie"></span>' : '') + '</button>'; }).join('') + '</div>';
  }
  function dessinerAccueil() {
    var ici = conseil(), a = document.activeElement, f = a && a.dataset ? a.dataset.l : null; $('#accueil').innerHTML = '<div id="plan">' + plan(ici) + '</div><div id="lieu">' + cartes(ici) + '</div>';
    qsa('[data-va]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; });
    qsa('[data-l]').forEach(function (g) { g.onclick = function () { choisir(+g.dataset.l); }; g.onkeydown = function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); choisir(+g.dataset.l); } }; if (f !== null && g.dataset.l === f) g.focus({ preventScroll: true }); });
  }
  function choisir(i) { lieu = i; S.bruit('pose'); dessinerAccueil(); var q = V.LIEUX[i]; dit(q.nom + '. ' + q.dit, 'content', du(i).map(function (x) { return x.titre; }).join(' ; ') + '.'); var z = $('#lieu'); if (z.getBoundingClientRect().bottom > innerHeight) z.scrollIntoView({ block: 'end', behavior: VITE || CALME ? 'auto' : 'smooth' }); }
  function accueil() {
    quitter(); var fait = Object.keys(memo.faits).length, ici = conseil(); if (ici && ici.lieu < 5) lieu = ici.lieu;
    document.body.className = 'cahier e-accueil'; document.body.dataset.ecran = 'accueil'; $('#stand').hidden = true; $('#accueil').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'Le village qui décide'; $('#points').innerHTML = '';
    if (location.hash) history.replaceState(null, '', location.pathname + location.search);
    dessinerAccueil(); scrollTo(0, 0);
    $('#etoile').setAttribute('aria-pressed', petit);
    dit(petit ? ici ? 'Touche la carte qui brille !' : 'Bravo ! Touche une carte pour rejouer.' : !ici ? 'Tout le village est éclairé ! Refais ce que tu veux : les tirages changent.' : fait ? 'Te revoilà ! On continue ? Touche la carte qui brille, ou un autre lieu.' : 'Bonjour, je suis Olive ! Comment vit-on tous ensemble ? Le village a cinq lieux. Touche la carte qui brille.');
  }
  $('#maison').onclick = accueil;

  /* ---------- une situation ---------- */
  var x = null, e = null, ordre = [], k = 0, essais = 0, posees = {}, tour = 0, verrou = false, occupe = false, main = null, tire = null;
  function quitter() { tour++; S.taire(); x = null; occupe = false; main = null; tire = null; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 20) : ms); }
  var Z = {
    dire: function (t, h) { dit(t, h || 'cherche'); aide = true; }, bruit: S.bruit,
    anime: function (ms, f) {
      occupe = true; $('#outils').classList.add('occupe'); qsa('#outils button').forEach(function (b) { b.setAttribute('aria-disabled', true); }); var ici = tour, t0 = 0, duree = VITE ? 60 : CALME ? 1 : ms;
      requestAnimationFrame(function image(t) { if (ici !== tour) return; t0 = t0 || t; var q = Math.min(1, (t - t0) / duree); f(q); scene(); if (q < 1) return requestAnimationFrame(image); occupe = false; $('#outils').classList.remove('occupe'); S.bruit('droit'); agir(); });
    }
  };
  function etape() { return x && x.etapes[ordre[k]]; }
  // une question se fige la première fois qu'on la pose : si elle revient, c'est bien la même
  function posee() { var i = ordre[k], q = etape(); if (posees[i]) return posees[i]; posees[i] = { e: JSON.stringify(e), dit: dire(q.dit, e), choix: dire(q.choix, e), oui: dire(q.oui, e), non: dire(q.non, e) }; return posees[i]; }
  function aussi() { if (x.petit) return ''; var q = etape(), t = q.aussi ? dire(q.aussi, e) : '', l = q.pari || q.choix ? qsa('#outils .gros').map(function (b) { return b.dataset.dit; }) : []; return (t + (l.length ? (t ? ' ' : '') + 'Au choix : ' + l.join(' ; ou : ') + '.' : '')).trim(); }
  function consigne() { return etape().choix ? posee().dit : dire(etape().dit, e); }
  function ouvrir(id) {
    var y = V.un(id); if (!y) return accueil(); quitter(); x = petit && Q.liste[id] ? Q.etape(y) : y; e = x.init(niveau()); e.o = e.o || {}; ordre = x.etapes.map(function (_, i) { return i; }); k = 0; posees = {}; verrou = false; if (x.lieu < 5) lieu = x.lieu;
    document.body.className = 'cahier e-stand'; document.body.dataset.ecran = id; document.body.style.setProperty('--ton', x.lieu < 5 ? V.LIEUX[x.lieu].ton : '#ffc445');
    $('#accueil').hidden = true; $('#stand').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(x.titre); history.replaceState(null, '', '#' + id); entrer(); tout(); scrollTo(0, 0); dit(consigne(), etape().si ? 'content' : 'cherche', aussi());
  }
  function entrer() { var q = etape(); essais = 0; main = null; if (posees[ordre[k]]) { e = JSON.parse(posees[ordre[k]].e); return; } if (q.ouvre) e.o[q.ouvre] = 1; if (q.debut) q.debut(e); }
  function points() { var z = $('#points'); z.setAttribute('aria-label', 'Étape ' + Math.min(k + 1, ordre.length) + ' sur ' + ordre.length); z.innerHTML = ordre.map(function (_, i) { return '<i class="' + (i < k ? 'fait' : i === k ? 'ici' : '') + '"></i>'; }).join(''); }
  function scene() {
    var z = $('#scene'), a = document.activeElement, f = a && z.contains(a) && a.dataset ? ['g', 'p', 'z'].filter(function (q) { return a.dataset[q]; }).map(function (q) { return '[data-' + q + '="' + a.dataset[q] + '"]'; })[0] : null;
    z.innerHTML = '<svg viewBox="0 0 360 300" role="group" aria-label="' + insec(x.titre) + '">' + x.scene(e) + '</svg>'; if (main && !z.querySelector('[data-p="' + main + '"]')) main = null; viser(); if (f) { f = z.querySelector(f); if (f) f.focus({ preventScroll: true }); }
  }
  function viser() { $('#scene').classList.toggle('vise', !!main); qsa('#scene [data-p]').forEach(function (g) { g.classList.toggle('pris', g.dataset.p === main); }); }
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + (cl || ''); b.textContent = insec(t); b.dataset.dit = t; b.onclick = f; return b; }
  function outils() {
    var z = $('#outils'), q = etape(), a = document.activeElement, ici = a && z.contains(a) ? a.textContent : ''; z.innerHTML = ''; z.className = ''; if (!q) return;
    if (q.pari) { z.className = 'question pari' + (q.pari.some(function (t) { return t.length > 24; }) ? ' longues' : ''); q.pari.forEach(function (t, i) { var b = bouton(t, 'parier', function () { parier(i, b); }); b.dataset.n = i; z.appendChild(b); }); return; }
    if (q.choix) { var l = posee().choix; z.className = 'question' + (l.some(function (t) { return t.length > 24; }) ? ' longues' : ''); P.melange(l.map(function (_, i) { return i; })).forEach(function (n) { var b = bouton(l[n], 'reponse' + (q.duo ? ' image' : ''), function () { repondre(n, b); }); if (q.duo) { b.innerHTML = q.duo[n]; b.setAttribute('aria-label', insec(l[n])); } b.dataset.n = n; z.appendChild(b); }); return; }
    var rang = document.createElement('div'); rang.className = 'rang';
    (x.outils ? x.outils(e) : []).forEach(function (q) { rang.appendChild(bouton(q.nom, q.cl || '', function () { if (verrou || occupe) return; q.f(e, Z); if (!occupe) agir(); })); });
    if (rang.firstChild) z.appendChild(rang); if (ici) qsa('button', z).some(function (b) { if (b.textContent === ici) { b.focus({ preventScroll: true }); return true; } });
  }
  function tout() { scene(); outils(); points(); }
  function agir() { if (!x) return; scene(); outils(); verifier(); }
  function verifier() { if (verrou || occupe || !etape() || !etape().si || !etape().si(e)) return; main = null; viser(); suivre(dire(etape().oui, e) || 'Oui !', true); }
  function parier(i, b) { if (verrou) return; e.pari = i; b.classList.add('mis'); S.bruit('pose'); suivre('C’est noté !', true); }
  function repondre(n, b) {
    if (verrou) return; var q = posee(); essais++; if (essais === 1 && J && J.resultat && ordre.indexOf(ordre[k]) === k) try { J.resultat(n === 0); } catch (z) { /* sans joueur */ }
    if (n === 0) { b.classList.add('bon'); qsa('#outils .gros').forEach(function (y) { y.disabled = true; }); S.bruit('juste'); suivre(q.oui); return; }
    b.classList.add('faux'); b.disabled = true; S.bruit('non'); if (!x.petit && ordre.indexOf(ordre[k], k + 1) < 0) { ordre.push(ordre[k]); points(); } dit(q.non, 'cherche');
  }
  function suivre(oui, vite) {
    verrou = true; k++; points(); visage('bravo');
    if (k < ordre.length) { if (vite) avancer(oui); else apres(900, function () { avancer(oui); }); return; }
    var m = x.petit ? memo.petits : memo.faits, neuve = !m[x.id]; m[x.id] = 1; if (neuve) garder(CLE, memo); outils(); scene(); dit(oui, 'bravo'); apres(Math.max(1800, 900 + oui.length * 75), fin);
  }
  function avancer(oui) { verrou = false; var revient = !!posees[ordre[k]]; entrer(); tout(); dit(oui + (revient ? ' Reprenons une question. ' : ' ') + consigne(), etape().si ? 'bravo' : 'cherche', aussi()); }

  /* ---------- la fin : ce qu'on retient, des questions à retourner, un essai chez soi ---------- */
  function fin() {
    if (x.petit) {
      var id = x.id, apres = conseil(), C = $('#feuille'), b1 = bouton(apres ? 'Continuer' : 'Le village', 'un', function () { if (apres) ouvrir(apres.id); else accueil(); }), b2 = bouton('Encore', '', function () { ouvrir(id); }); C.hidden = false;
      C.innerHTML = '<div class="carton"><div class="haut">' + D.olive('bravo') + '<h2>' + insec(x.petit.idee) + '</h2></div><div class="rang" id="fbs"></div></div>'; b1.id = 'suite'; b2.id = 'encore'; $('#fbs').appendChild(b1); $('#fbs').appendChild(b2); b1.focus({ preventScroll: true }); S.bruit('juste'); dernier = x.petit.idee; S.dire(dernier); return;
    }
    var y = x, n = niveau(), petit = n !== null ? n < 6 : y.niv < 6, reste = V.liste.filter(function (q) { return !memo.faits[q.id]; }), suite = reste.filter(function (q) { return q.lieu === y.lieu && (n === null || Math.abs(q.niv - n) < 4); })[0] || conseil(), F = $('#feuille'), q = petit ? y.cartes.slice(0, 1) : y.cartes; F.hidden = false;
    F.innerHTML = '<div class="carton"><div class="haut">' + D.olive('bravo') + '<h2>' + insec(y.retenir) + '</h2></div><div class="retourner">' + q.map(function (c, i) { return '<button type="button" class="tourne" data-c="' + i + '" aria-expanded="false"><b>' + insec(c[0]) + '</b><span hidden>' + insec(c[1]) + '</span></button>'; }).join('') + '</div>' + (petit ? '' : '<p class="methode"><b>L’astuce</b>' + insec(y.methode) + '</p>') + '<p class="chezsoi"><b>En vrai, à la maison</b>' + insec(y.maison) + '</p><div class="rang" id="fbs"></div><div class="liens">' + y.jeux.map(function (l) { return '<a href="../' + l[0] + '/">' + insec(l[1]) + '</a>'; }).join('') + '</div></div>';
    qsa('.tourne').forEach(function (b) { b.onclick = function () { var c = y.cartes[+b.dataset.c], s = b.querySelector('span'), ouvert = s.hidden; s.hidden = !ouvert; b.setAttribute('aria-expanded', ouvert); b.classList.toggle('vue', ouvert); S.bruit('pose'); if (ouvert) S.dire(dernier = c[1]); }; });
    var z = $('#fbs'), a = bouton(suite ? 'Continuer' : 'Le village', 'un', function () { if (suite) ouvrir(suite.id); else accueil(); }), c = bouton('Encore', '', function () { ouvrir(y.id); }), v = bouton('Le village', '', accueil), r = bouton('Réécouter', '', function () { S.dire(dernier); }); a.id = 'suite'; c.id = 'encore'; [a].concat(suite ? [v] : [], [c, r]).forEach(function (q) { z.appendChild(q); }); a.focus({ preventScroll: true }); F.scrollTop = 0; F.firstChild.scrollTop = 0;
    S.bruit('juste'); dernier = y.retenir + ' ' + q.map(function (c) { return c[0]; }).join(' ') + ' Touche une question pour voir la réponse. ' + (petit ? '' : 'L’astuce : ' + y.methode + ' ') + 'En vrai, à la maison : ' + y.maison; S.dire(dernier);
  }

  /* ---------- les gestes dans le dessin : toucher, ou glisser une pièce ---------- */
  var zone = $('#scene');
  function libre() { return x && !verrou && !occupe && etape() && !!etape().si; }
  function toucher(g) { if (!libre() || !x.toucher || !x.toucher[g.dataset.g]) return; x.toucher[g.dataset.g](e, Z); agir(); }
  function poser(q, z) { if (!libre() || !x.poser) return; var c = x.poser(e, q, z, Z); main = null; if (typeof c === 'string') { S.bruit('non'); Z.dire(c); scene(); return; } agir(); }
  function prendre(g) { main = main === g.dataset.p ? null : g.dataset.p; S.bruit('enleve'); viser(); if (main && libre()) S.dire(g.getAttribute('aria-label')); }
  // toucher un endroit : la pièce en main y va ; s'il n'y a qu'une pièce, inutile de la prendre d'abord
  function viserZone(z) { var l = qsa('[data-p]', zone); if (!main && l.length === 1) main = l[0].dataset.p; if (main) poser(main, z.dataset.z); else if (libre() && l.length) Z.dire('Touche d’abord ce que tu veux poser, puis l’endroit.', 'content'); }
  function sous(X, Y) {      // l'endroit sous le doigt, ou le plus proche à moins d'un doigt
    var b = null, d = 27; qsa('[data-z] .cible', zone).forEach(function (r) { var q = r.getBoundingClientRect(), dx = Math.max(q.left - X, 0, X - q.right), dy = Math.max(q.top - Y, 0, Y - q.bottom), h = Math.sqrt(dx * dx + dy * dy); if (h < d) { d = h; b = r.parentNode; } }); return b;
  }
  function survol(z) { qsa('[data-z].sur', zone).forEach(function (q) { if (q !== z) q.classList.remove('sur'); }); if (z) z.classList.add('sur'); }
  zone.addEventListener('pointerdown', function (ev) {
    var g = ev.target.closest('[data-p]'); if (!g || tire || !libre() || ev.button) return; var m = zone.firstChild.getScreenCTM(), r = g.getBoundingClientRect(); ev.preventDefault();
    tire = { g: g, id: ev.pointerId, X: ev.clientX, Y: ev.clientY, z: m.a, x: +g.dataset.x, y: +g.dataset.y, bouge: false, cx: r.left + r.width / 2 - ev.clientX, cy: r.top + r.height / 2 - ev.clientY }; try { zone.setPointerCapture(ev.pointerId); } catch (z) { /* rien */ }
  });
  zone.addEventListener('pointermove', function (ev) {
    if (!tire || ev.pointerId !== tire.id) return; var dx = ev.clientX - tire.X, dy = ev.clientY - tire.Y; if (!tire.bouge && dx * dx + dy * dy < 64) return;
    if (!tire.bouge) { tire.bouge = true; main = null; zone.classList.add('vise'); tire.g.classList.add('vole'); tire.g.parentNode.appendChild(tire.g); S.bruit('enleve'); } tire.g.setAttribute('transform', 'translate(' + (tire.x + dx / tire.z) + ' ' + (tire.y + dy / tire.z) + ')'); survol(ou(ev));
  });
  function ou(ev) { return sous(ev.clientX, ev.clientY) || sous(ev.clientX + tire.cx, ev.clientY + tire.cy); }
  function lacher(ev) {
    if (!tire || ev.pointerId !== tire.id) return; var q = tire, z = q.bouge && ev.type === 'pointerup' ? ou(ev) : null; tire = null; if (!x) return;
    if (!q.bouge) { if (ev.type === 'pointerup') prendre(q.g); return; } main = null; if (z) poser(q.g.dataset.p, z.dataset.z); else scene();
  }
  zone.addEventListener('pointerup', lacher); zone.addEventListener('pointercancel', lacher);
  zone.addEventListener('click', function (ev) { if (ev.target.closest('[data-p]')) return; var g = ev.target.closest('[data-g]'), z = ev.target.closest('[data-z]'); if (g) toucher(g); else if (z && libre()) viserZone(z); });
  zone.addEventListener('keydown', function (ev) { if (ev.key !== 'Enter' && ev.key !== ' ') return; var g = ev.target.closest('[data-g], [data-p], [data-z]'); if (!g) return; ev.preventDefault(); if (g.dataset.g) toucher(g); else if (g.dataset.p) { if (libre()) prendre(g); } else if (libre()) viserZone(g); });

  window.addEventListener('hashchange', function () { var i = location.hash.slice(1); if (i && (!x || x.id !== i)) ouvrir(i); });
  window.Decide = { ouvrir: ouvrir, accueil: accueil, conseil: conseil, etat: function () { return { id: x && x.id, k: k, n: ordre.length, i: ordre[k], e: e, main: main, verrou: verrou, occupe: occupe, faits: memo.faits, petit: petit, petits: memo.petits, fin: !$('#feuille').hidden }; } };
  if (V.un(location.hash.slice(1))) ouvrir(location.hash.slice(1)); else accueil();
})();
