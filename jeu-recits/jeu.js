/* Entre dans l'histoire : la bibliothèque, les moments à vivre, puis trois pages : le vrai texte, le dire à voix haute, l'histoire derrière.
 * Les moments sont dans recits.js (joués par moments.js), les dessins dans scenes/, les extraits et les vers dans textes.js, le reste dans derriere.js et vraies.js, la voix dans voix.js.
 * Gardé sur l'appareil : recits-v1 { faits: { récit: 1, 'récit-dire': 1 } } (joueurs.js en fait des points) ; recits-v1-journal { muet, lus: { récit: 1 } }.
 * Tout est ouvert. Le livre qui brille et la longueur des textes suivent le niveau (Joueurs.difficulte), jamais affiché. Un autre choix que l'auteur n'est pas une erreur. Le jeu n'enregistre pas la voix. */
(function () {
  'use strict';
  var Q = window.Recits, M = window.Moments, X = window.Scenes, T = window.Textes, B = window.Derriere, V = window.VraiesRecits, D = window.Dessins, S = window.Son, J = window.Joueurs, CLE = 'recits-v1', JOURNAL = 'recits-v1-journal';
  var graine = /[?&]graine=(\d+)/.exec(location.search), alea = graine ? D.alea(+graine[1]) : Math.random, $ = function (s) { return document.querySelector(s); };
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* sans mémoire */ } }
  var memo = { faits: {} }, lu = lire(CLE).faits || {}, lj = lire(JOURNAL), carnet = { muet: lj.muet === true, lus: {} };
  Q.L.forEach(function (r) { [r.id, r.id + '-dire'].forEach(function (i) { if (lu[i] === 1) memo.faits[i] = 1; }); if (lj.lus && lj.lus[r.id] === 1) carnet.lus[r.id] = 1; }); S.muet = carnet.muet;
  function insec(t) { return String(t).replace(/ ([?!:;»%…])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/— /g, '—\u00a0'); }
  function el(b, cl, t) { var x = document.createElement(b); if (cl) x.className = cl; if (t !== undefined) x.textContent = insec(t); return x; }
  function bouton(t, cl, f, id) { var b = el('button', 'c-bouton gros ' + (/\bun\b/.test(cl || '') ? '' : 'second ') + (cl || ''), t); b.type = 'button'; b.onclick = f; if (id) b.id = id; return b; }
  function gagner(i) { if (!memo.faits[i]) { memo.faits[i] = 1; garder(CLE, memo); } }
  function niveau() { try { return J && J.difficulte ? J.difficulte() : null; } catch (e) { return null; } }
  function court() { var n = niveau(); return n === null || n === undefined || n <= 6; }
  function long(t) { return Array.isArray(t) ? t[court() ? 0 : 1] : t; }

  /* ---------- la voix ---------- */
  var dernier = '', chrono = 0;
  function parler(t, haut) { dernier = t; S.dire(t.replace(/\[…\]/g, ' '), haut); }
  function dit(t, avant) { $('#bulle').textContent = insec(t); parler((avant ? avant + ' ' : '') + t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = carnet.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, carnet); boutonSon(); };

  // les couleurs partagées d'un dessin portent un nom : on les rend uniques, il y a huit dessins dans la bibliothèque
  var dessins = 0; function propre(s) { var n = '_' + (++dessins); return s.replace(/ id="(\w+)"/g, ' id="$1' + n + '"').replace(/url\(#(\w+)\)/g, 'url(#$1' + n + ')').replace(/href="#(\w+)"/g, 'href="#$1' + n + '"'); }
  function dessin(s) { return '<svg viewBox="0 0 360 300" aria-hidden="true">' + propre(s) + '</svg>'; }
  var COUVERTURE = { corbeau: ['coeur', {}], poucet: ['semer', { e: 1, n: 2 }], ananse: ['recolte', { n: 0 }], cyclope: ['ami', {}], singe: ['saut', { n: 2 }], alibaba: ['sesame', { fini: true }], cosette: ['anse', { e: 1, n: 4, fini: true }], cyrano: ['insulte', { c: 1 }] };
  function etat(o) { var s = { e: 0, n: 0, v: 0, c: -1, x: '', vu: {}, repos: 0, fini: false }; Object.keys(o).forEach(function (k) { s[k] = o[k]; }); return s; }
  function couverture(id) { return dessin(X[id](COUVERTURE[id][0], etat(COUVERTURE[id][1]))); }
  function adresse(h) { try { history.replaceState(null, '', location.pathname + location.search + (h ? '#' + h : '')); } catch (e) { /* sans adresse */ } }

  /* ---------- les écrans ---------- */
  var x = null, m = null, k = 0, place = 0, ici = '';
  window.Cahier.habiller(document.body, (J && J.possible && J.actif() || {}).age || 8, 'F', 'francais');      // the common style: letters, sizes and paper follow the age
  function ecran(nom, titre, ton) { clearTimeout(chrono); S.taire(); ici = nom; document.body.className = 'cahier e-' + nom; document.body.dataset.ecran = nom; $('#accueil').hidden = nom !== 'accueil'; $('#histoire').hidden = nom !== 'histoire'; $('#page').hidden = nom !== 'page'; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; $('#titre b').textContent = insec(titre); document.body.style.setProperty('--ton', ton || '#7a2f45'); }
  // où l'on en est : un point par moment, puis le livre, la voix, et derrière
  function pas(i) { var n = x ? x.moments.length + 3 : 0, p = $('#pas'); p.innerHTML = ''; for (var j = 0; j < n; j++) { var q = el('i', (j < i ? 'fait' : j === i ? 'la' : '') + (j >= n - 3 ? ' page' : '')); p.appendChild(q); } p.setAttribute('aria-label', n ? 'Étape ' + (i + 1) + ' sur ' + n : ''); }

  /* ---------- la bibliothèque ---------- */
  function conseil() { var n = niveau(), l = Q.L.filter(function (r) { return !memo.faits[r.id]; }); if (n === null || n === undefined) n = 5; return l.filter(function (r) { return r.niv <= n && r.niv >= n - 3; }).pop() || l[0] || null; }
  function nb() { return Q.L.filter(function (r) { return memo.faits[r.id]; }).length; }
  function accueil(de) {
    ecran('accueil', 'Entre dans l’histoire'); x = m = null; pas(0); adresse(location.hash === '#creuser' ? 'creuser' : ''); var n = nb(), c = conseil(), A = $('#accueil'), t = !c ? 'Tu as vécu tous les récits ! Reviens dans celui que tu préfères, et choisis autrement.' : n ? 'Te revoilà ! Dans quel livre entres-tu ?' : 'Touche un livre : tu entres dedans, et c’est toi qui choisis !'; A.innerHTML = '';
    var h = el('div', 'bas'), q = el('p', 'mot', t), p = el('p'); q.id = 'mot'; p.id = 'compte'; p.setAttribute('role', 'img'); p.setAttribute('aria-label', n + ' récits vécus sur ' + Q.L.length); p.innerHTML = '<span style="width:' + 100 * n / Q.L.length + '%"></span><b>' + n + ' / ' + Q.L.length + '</b>'; h.appendChild(q); h.appendChild(p); A.appendChild(h);
    var G = el('div', 'livres'); Q.L.forEach(function (r) { var b = el('button', 'livre' + (memo.faits[r.id] ? ' fait' : '') + (r === c ? ' ici' : '')), i = el('span', 'image'); b.type = 'button'; b.dataset.va = r.id; b.style.setProperty('--f', r.ton); i.innerHTML = couverture(r.id) + (memo.faits[r.id] ? '<i class="etoile' + (memo.faits[r.id + '-dire'] ? ' or' : '') + '"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 2l3 6.600 7 .8-5.200 4.900L18.300 21 12 17.500 5.700 21l1.500-6.700L2 9.400l7-.8z"/></svg></i>' : ''); b.appendChild(i); b.appendChild(el('b', '', r.nom)); b.appendChild(el('small', '', r.ou + ', ' + r.quand)); if (memo.faits[r.id]) b.setAttribute('aria-label', r.nom + ', vécu' + (memo.faits[r.id + '-dire'] ? ' et dit à voix haute' : '')); b.onclick = function () { place = window.scrollY; ouvrir(r.id); }; G.appendChild(b); }); A.appendChild(G); var K = el('p'); K.setAttribute('data-creuser', ''); A.appendChild(K); if (window.Creuser) window.Creuser.entree();   // la question à creuser (joueurs/creuser.js)
    window.scrollTo(0, de ? place : 0); parler(t);
  }
  $('#maison').onclick = function () { accueil(true); };

  /* ---------- vivre la scène ---------- */
  function ouvrir(id) { var r = Q.un(id); if (!r) return accueil(); x = r; k = 0; adresse(id); moment(); }
  function moment() { ecran('histoire', x.nom, x.ton); window.scrollTo(0, 0); m = M.cree(x, k, alea, !court()); pas(k); peinture(); dit(m.dit); }
  function scene() { $('#image').innerHTML = dessin(m.svg()); }
  function peinture() {
    scene(); var z = $('#zones'), o = $('#outils'), c = m.curseur(); z.innerHTML = ''; o.innerHTML = ''; o.className = m.boutons().length > 2 ? 'choix' : '';
    m.zones().forEach(function (q) { var b = el('button'); b.type = 'button'; b.dataset.z = q.id; b.setAttribute('aria-label', q.nom); b.style.cssText = 'left:' + (q.x - q.l / 2) / 3.6 + '%;top:' + (q.y - q.h / 2) / 3 + '%;width:' + q.l / 3.6 + '%;height:' + q.h / 3 + '%'; b.onclick = function () { toucher(q.id); }; z.appendChild(b); });
    m.boutons().forEach(function (q) { var b = bouton(q.nom, (q.un ? 'un' : 'choix') + (q.barre ? ' barre' : ''), function () { toucher(q.id); }); b.dataset.z = q.id; o.appendChild(b); });
    if (c) glissiere(c, o);
  }
  var regle = null, doigt = null;
  function glissiere(c, o) {
    var L = el('label', 'glisse'), i = document.createElement('input'), n = el('b', '', c.nom + ' : ' + c.dit); L.appendChild(n); i.type = 'range'; i.id = 'curseur'; i.min = c.min; i.max = c.max; i.step = 1; i.value = c.v; i.setAttribute('aria-label', c.nom); L.appendChild(i);
    function va(v, lache) { v = Math.max(c.min, Math.min(c.max, v)); i.value = v; var e = m, r = m.regle(v, lache), d = m.curseur(); if (d && i.isConnected) { i.setAttribute('aria-valuetext', d.dit); n.textContent = insec(c.nom + ' : ' + d.dit); i.style.setProperty('--v', v + '%'); } if (r) suite(r, e === m && d && r.bruit === 'non'); else scene(); }
    i.oninput = function () { va(+i.value, false); }; i.onchange = function () { va(+i.value, true); }; i.style.setProperty('--v', c.v + '%');
    function cran(s, q, nom) { var b = bouton(s, 'cran', function () { va(+i.value + q * 10, true); var y = document.getElementById(b.id); if (y) y.focus({ preventScroll: true }); }, q < 0 ? 'moins' : 'plus'); b.setAttribute('aria-label', nom); return b; }
    var rang = el('div', 'reglage'); rang.appendChild(cran('−', -1, 'Un peu moins')); rang.appendChild(L); rang.appendChild(cran('+', 1, 'Un peu plus')); o.appendChild(rang); regle = { c: c, va: va, i: i };
  }
  $('#scene').addEventListener('pointerdown', function (ev) { if (ici !== 'histoire' || !m || m.fini || !m.curseur() || !regle || !regle.i.isConnected) return; doigt = { x: ev.clientX, y: ev.clientY, v: +regle.i.value, l: $('#scene .tableau').clientWidth, a: false }; });
  window.addEventListener('pointermove', function (ev) { if (!doigt || !regle || !regle.i.isConnected) return; var v = regle.c.sens === 'v', d = v ? doigt.y - ev.clientY : ev.clientX - doigt.x; if (Math.abs(d) > 6) doigt.a = true; if (doigt.a) regle.va(Math.round(doigt.v + d / doigt.l * (v ? 170 : 130)), false); });
  function lever() { var d = doigt; doigt = null; if (d && d.a && regle && regle.i.isConnected) regle.va(+regle.i.value, true); } window.addEventListener('pointerup', lever); window.addEventListener('pointercancel', lever);
  function toucher(id) { if (!m || m.fini) return; var r = m.touche(id); if (r) suite(r, false); }
  function suite(r, reste) {
    var a = document.activeElement, dans = a && a.closest && a.closest('#zones, #outils'), id = dans && a.dataset.z; S.bruit(r.bruit);
    if (reste) scene(); else { peinture(); if (dans && !m.fini) { var f = (id && document.querySelector('[data-z="' + id + '"]')) || $('#zones button, #outils button, #curseur'); if (f) f.focus({ preventScroll: true }); } }
    dit(r.bulle); if (m.fini) finir();
  }
  function finir() {
    var o = $('#outils'), der = k === x.moments.length - 1, b = bouton(der ? T[x.id].notre ? 'Lire le récit' : 'Lire le vrai texte' : 'Et ensuite ?', 'un', function () { if (der) texte(); else { k++; moment(); } }, 'ensuite'); if (der) gagner(x.id);
    o.innerHTML = ''; o.className = ''; o.appendChild(b); o.appendChild(bouton('Revivre', '', moment, 'revivre')); b.focus({ preventScroll: true });
  }

  /* ---------- les pages ---------- */
  function page(i, titre) { ecran('page', x.nom, x.ton); m = null; pas(x.moments.length + i); window.scrollTo(0, 0); var P = $('#page'), C = el('div', 'papier'); P.innerHTML = ''; P.appendChild(C); if (i) { var b = el('div', 'bandeau'); b.innerHTML = couverture(x.id); C.appendChild(b); } C.appendChild(el('h2', '', titre)); return C; }
  function pied(C, l) { var r = el('div', 'rang pied'); l.forEach(function (b) { r.appendChild(b); }); C.appendChild(r); return r; }

  // le vrai texte : une ligne se touche et se lit, un mot difficile s'explique
  function texte() {
    var t = T[x.id], C = page(0, t.titre), L = el('div', 'lignes' + (t.vers ? ' vers' : '')), n = court() ? t.court : t.lignes.length, sens = el('p', 'sens', 'Touche une ligne pour l’entendre, ou un mot souligné pour le comprendre.'), plus; sens.id = 'sens'; sens.setAttribute('aria-live', 'polite'); C.classList.add('livre-ouvert');
    C.appendChild(el('p', 'par', t.par)); if (t.notre) C.appendChild(el('p', 'notre', t.notre)); C.appendChild(L);
    function montre(a, b) { t.lignes.slice(a, b).forEach(function (l, i) { if (l === '[…]') { L.appendChild(el('p', 'saut', '[…]')); return; } var p = el('p', 'ligne'); p.dataset.l = a + i; p.tabIndex = 0; p.setAttribute('role', 'button'); decoupe(p, l, t.mots); function va() { [].forEach.call(L.querySelectorAll('.dite'), function (q) { q.classList.remove('dite'); }); p.classList.add('dite'); parler(l); } p.onclick = va; p.onkeydown = function (ev) { if (ev.target === p && (ev.key === 'Enter' || ev.key === ' ')) { ev.preventDefault(); va(); } }; L.appendChild(p); }); }
    montre(0, n); C.appendChild(sens); C.appendChild(el('small', 'credit', (t.source || 'Récit écrit pour ce jeu.') + (t.notre || t.relu ? '' : ' Passage à relire : nous n’avons pas encore pu le comparer au livre, un mot peut différer.')));
    if (n < t.lignes.length) { plus = bouton('Lire la suite', '', function () { plus.remove(); montre(n, t.lignes.length); parler(t.lignes.slice(n).join(' ')); }, 'suite'); }
    pied(C, [bouton('À toi de le dire !', 'un', dire, 'vers-dire')].concat(plus ? [plus] : [])); carnet.lus[x.id] = 1; garder(JOURNAL, carnet); parler(t.lignes.slice(0, n).join(' '));
  }
  function decoupe(p, l, mots) {      // dans une autre langue : la ligne traduite, et ses propres mots soulignés
    var W = window.Langues, autre = W && W.active, vus = {}, re = /([A-Za-zÀ-ÿœŒ]+)/; Object.keys(mots).forEach(function (m) { vus[autre ? W.t(m) : m] = m; });
    if (autre) { p.lang = W.langue; l = W.t(l); re = new RegExp('(' + Object.keys(vus).join('|') + ')'); }
    l.split(re).forEach(function (s) { if (!Object.prototype.hasOwnProperty.call(vus, s)) { p.appendChild(document.createTextNode(insec(s))); return; } var b = el('button', 'motdur'), m = vus[s]; b.type = 'button'; b.dataset.mot = m; if (autre) b.lang = W.langue; b.textContent = s; b.onclick = function (ev) { ev.stopPropagation(); $('#sens').textContent = insec(m + ' : ' + mots[m]); parler(m + '. ' + mots[m]); }; p.appendChild(b); });
  }

  // dire : les pieds, la rime, puis la scène à deux voix
  function dire() { var d = T[x.id].dire; if (d.vers) pieds(0); else deux(); }
  function pieds(i) {
    var d = T[x.id].dire, W = window.Langues, ve = W && W.active ? W.t(d.vers[i]) : d.vers[i], l = T.coupe(ve), n = T.pieds(ve), C = page(1, 'Tape les pieds du vers'), z = el('p', 'syllabes'), o = el('div', 'rang'), s = el('p', 'sens', i ? 'Au suivant ! Une tape par morceau de mot.' : 'En poésie, un « pied », c’est un morceau de mot. Dis le vers tout haut, et tape une fois par morceau.'), c = 0, ps = []; s.setAttribute('aria-live', 'polite');
    l.forEach(function (q) { if (q.mot && z.childNodes.length) z.appendChild(document.createTextNode(' ')); var b = el('span', q.dit ? 'syl' : q.muette ? 'syl muette' : 'signe'); if (ve !== d.vers[i]) b.lang = W.langue; b.textContent = insec(q.t); z.appendChild(b);      /* une autre langue a son vers, et ses syllabes */ if (q.dit) ps.push(b); }); C.appendChild(z); C.appendChild(s); C.appendChild(o); parler(s.textContent + ' ' + T.nu(d.vers[i]));
    var t = bouton('Tape !', 'tambour', function () { if (c >= n) return; ps[c].classList.add('oui'); c++; t.textContent = c < n ? c : 'Combien ?'; S.note([392, 440, 494, 523][c % 4]); if (c === n) combien(); }, 'tape'); o.appendChild(t);
    function combien() { o.innerHTML = ''; s.textContent = insec('Combien de pieds as-tu tapés ?'); parler(s.textContent); D.melange([8, 10, 12], alea).forEach(function (v) { var b = bouton(v, 'choix', function () { if (v !== n) { b.classList.add('barre'); S.bruit('non'); s.textContent = insec('Recompte les morceaux allumés : un doigt pour chacun.'); parler(s.textContent); return; } S.bruit('juste'); juste(); }); b.dataset.n = v; o.appendChild(b); }); o.firstChild.focus({ preventScroll: true }); }
    function juste() { var mu = l.some(function (q) { return q.muette; }); o.innerHTML = ''; s.textContent = insec(n + ' pieds ! ' + (n === 12 ? 'Un vers de douze pieds s’appelle un alexandrin.' : n === 10 ? 'C’est un décasyllabe.' : 'C’est un octosyllabe : il file, léger.') + (mu ? ' Le petit « e » en gris ne s’entend pas : au bout du vers, ou devant une voyelle, on ne le compte pas.' : '')); z.classList.add('comptes'); parler(s.textContent); var b = bouton(i + 1 < d.vers.length ? 'Un autre vers' : 'Et la rime ?', 'un', function () { if (i + 1 < d.vers.length) pieds(i + 1); else rime(); }, 'apres'); o.appendChild(b); if (i + 1 < d.vers.length && i) o.appendChild(bouton('La rime', '', rime, 'vers-rime')); b.focus({ preventScroll: true }); }
  }
  function rime() {
    var r = T[x.id].dire.rime, C = page(1, 'Trouve la rime'), s = el('p', 'sens', 'Quel mot finit avec le même son que « ' + r[0] + ' » ?'), o = el('div', 'rang'); s.setAttribute('aria-live', 'polite'); C.appendChild(el('p', 'syllabes', r[0])); C.appendChild(s); C.appendChild(o); parler(s.textContent);
    D.melange([r[1]].concat(r[2]), alea).forEach(function (w) { var b = bouton(w, 'choix', function () { if (w !== r[1]) { b.classList.add('barre'); S.bruit('non'); s.textContent = insec('Écoute la fin : ' + r[0] + ', ' + w + '. Ce n’est pas le même son.'); parler(s.textContent); return; } S.bruit('juste'); o.innerHTML = ''; s.textContent = insec(r[3] + ' C’est une rime !'); parler(s.textContent); var a = bouton('La scène à deux voix', 'un', deux, 'vers-voix'); o.appendChild(a); a.focus({ preventScroll: true }); }); b.dataset.r = w === r[1] ? 1 : 0; o.appendChild(b); });
  }
  function deux() {
    var d = T[x.id].dire, C = page(1, 'La scène à deux voix'), l = d.voix, a = l[0][0], b = l[1][0]; C.appendChild(el('p', 'texte', d.conseil)); C.appendChild(el('p', 'sens', 'Qui joues-tu ? Je fais l’autre voix. Ou jouez-la à deux, pour de vrai !')); parler(d.conseil + ' Qui joues-tu ?');
    pied(C, [bouton(a, 'choix', function () { jouer(a); }, 'role-0'), bouton(b, 'choix', function () { jouer(b); }, 'role-1'), bouton('On est deux', 'choix', function () { jouer(''); }, 'role-2')]);
  }
  function jouer(role) {
    var l = T[x.id].dire.voix, C = page(1, 'La scène à deux voix'), z = el('div', 'dialogue'), i = -1, b = bouton('C’est dit !', 'un', suivant, 'dit'); C.appendChild(z); pied(C, [b]);
    function suivant() {
      if (++i >= l.length) { gagner(x.id + '-dire'); S.bruit('juste'); C.appendChild(el('p', 'sens', 'Rideau ! Tu as joué toute la scène. Bravo !')); parler('Rideau ! Tu as joué toute la scène. Bravo !'); b.parentNode.remove(); var f = bouton('Et derrière ?', 'un', derriere, 'vers-derriere'); pied(C, [f, bouton('Changer de rôle', '', deux, 'autre-role')]); f.focus({ preventScroll: true }); bas(f); return; }
      var moi = !role || l[i][0] === role, p = el('p', 'replique' + (moi ? ' moi' : '') + (i % 2 ? ' droite' : '')); p.appendChild(el('b', '', l[i][0])); p.appendChild(document.createTextNode(insec(l[i][1]))); [].forEach.call(z.children, function (q) { q.classList.remove('dite'); }); p.classList.add('dite'); z.appendChild(p); b.textContent = moi ? 'C’est dit !' : 'À moi !'; if (moi) { S.taire(); dernier = l[i][1]; } else parler(l[i][1].replace(/\([^)]*\)/g, ''), i % 2 ? 0.75 : 1.2); b.focus({ preventScroll: true }); bas(b);
    }
    suivant();
  }
  function bas(q) { try { q.scrollIntoView({ block: 'nearest' }); } catch (e) { /* vieux navigateur */ } }

  // l'histoire derrière l'histoire, la vraie image, puis tout ce qui est à côté
  function derriere() {
    var C = page(2, 'L’histoire derrière'), v = V[x.id], n = 0, z = el('div', 'fonds'), P, b; C.appendChild(z);
    P = pied(C, []); carte();
    function carte() {
      var q = B[x.id][n], f = el('section', 'fond' + (q[3] ? ' debat' : '')), t = court() ? q[1] : q[2]; f.appendChild(el('h3', '', q[0])); if (q[3]) f.appendChild(el('p', 'tampon', 'On en discute encore')); f.appendChild(el('p', 'texte', t)); z.appendChild(f); if (!n && v) f.appendChild(image(v)); n++; P.innerHTML = '';
      if (n < B[x.id].length) b = bouton('Et encore ?', 'un', function () { S.bruit('papier'); carte(); }, 'encore'); else { voisins(z); b = bouton('Un autre livre', 'un', function () { accueil(false); }, 'autre'); P.appendChild(b); b = null; } if (b) { P.appendChild(b); b.focus({ preventScroll: true }); } if (n > 1) try { f.scrollIntoView({ block: 'start' }); } catch (e) { /* vieux navigateur */ }
      parler(q[0] + (/[?!]$/.test(q[0]) ? ' ' : '. ') + t + (q[3] ? ' On en discute encore.' : ''));
    }
  }
  function image(v) { var f = el('figure', 'vraie'), im = document.createElement('img'), s = el('small', 'credit', v.quoi + (/[!?.]$/.test(v.quoi) ? ' ' : '. ') + v.par + ', '), a = el('a', '', v.lic); im.src = v.ou; im.alt = v.quoi; im.width = v.t[0]; im.height = v.t[1]; im.decoding = 'async'; f.appendChild(im); a.href = v.page; a.target = '_blank'; a.rel = 'noopener'; s.appendChild(a); f.appendChild(s); return f; }
  var NOTE = '<svg viewBox="0 0 100 100" aria-hidden="true"><circle cx="50" cy="50" r="44" fill="#ffd34d" stroke="#3a2210" stroke-width="5"/><path d="M40 28L74 50L40 72Z" fill="#3a2210"/></svg>', CIEL = '<svg viewBox="0 0 100 100" aria-hidden="true"><circle cx="50" cy="50" r="46" fill="#1c2255"/><path d="M50 50L22 30M50 50L80 34M50 50L46 82" stroke="#8f9ae0" stroke-width="5"/><circle cx="50" cy="50" r="13" fill="#ffd45c"/><circle cx="22" cy="30" r="8" fill="#fff"/><circle cx="80" cy="34" r="8" fill="#fff"/><circle cx="46" cy="82" r="8" fill="#fff"/></svg>', VOIX = '<svg viewBox="0 0 100 100" aria-hidden="true"><path d="M8 14H92V68H48L26 90V68H8Z" fill="#e0563f" stroke="#3a2210" stroke-width="5" stroke-linejoin="round"/><path d="M26 34H74M26 48H60" stroke="#fff" stroke-width="7" stroke-linecap="round"/></svg>';
  function voisin(z, cl, href, im, nom, pourquoi) { var a = el('a', 'voisin ' + cl), i = el('span', 'petit'), t = el('span', 'dit'); a.href = href; i.innerHTML = im; a.appendChild(i); t.appendChild(el('b', '', nom)); t.appendChild(document.createTextNode(insec(pourquoi))); a.appendChild(t); z.appendChild(a); }
  function voisins(z) {
    var d = el('section', 'voisins'), g = Q.JEUX[x.id]; d.appendChild(el('h3', '', 'Et maintenant ?')); voisin(d, 'raconter', '../jeu-raconter/#recit-' + x.id, VOIX, 'Raconte-la à quelqu’un', 'Trois phrases à retenir, et l’histoire est à toi.');
    Q.voisins(x.id).forEach(function (k) { var r = Q.un(k[0]); if (r) voisin(d, 'recit', '#' + r.id, couverture(r.id), r.nom, k[1]); }); voisin(d, 'jeu', '../' + g[0], NOTE, g[1], g[2]); voisin(d, 'ciel', '../univers/#l:' + x.id, CIEL, 'À quoi ça ressemble ?', 'Son étoile, et tout ce qui la touche.'); z.appendChild(d);
  }
  document.addEventListener('keydown', function (ev) { if (ev.key === 'Escape' && ici !== 'accueil') accueil(true); });

  function route() { var h = location.hash.slice(1); if (Q.un(h)) ouvrir(h); else accueil(); }
  window.addEventListener('hashchange', function () { var h = location.hash.slice(1); if (h && (!x || x.id !== h)) route(); });
  window.RecitsJeu = { ouvrir: ouvrir, accueil: accueil, conseil: conseil, texte: texte, dire: dire, derriere: derriere, aller: function (i, j) { x = Q.un(i); k = j; adresse(i); moment(); }, etat: function () { return { id: x && x.id, k: k, ecran: ici, sorte: m && m.sorte, fini: !!(m && m.fini), suite: m && !m.fini ? m.suite() : null, faits: Object.keys(memo.faits), lus: Object.keys(carnet.lus), dernier: dernier, court: court() }; } };
  route();
})();
