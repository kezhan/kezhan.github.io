/* La rivière des histoires : la rivière à descendre, l'escale où une même scène se transforme sous le doigt, « Qui a écrit ça ? » et « Ma page ».
 * Les escales et leurs textes sont dans escales.js, la ville dans ville.js, les outils de dessin dans ../jeu-musee/dessins.js, la voix dans voix.js.
 * Gardé sur l'appareil : riviere-v1 { faits: { escale: 1, qui: 1, page: 1 } } (joueurs.js en fait des points) ; riviere-v1-journal { muet, vus } ; riviere-v1-pages [{ m: la manière, t: le texte, d: le jour }], ce que l'enfant écrit. Rien ne part ailleurs.
 * Tout est ouvert. L'escale où attend le bateau suit le niveau (Joueurs.difficulte), jamais affiché. */
(function () {
  'use strict';
  var E = window.Escales, V = window.Ville, D = window.Dessins, S = window.Son, J = window.Joueurs, CLE = 'riviere-v1', JOURNAL = 'riviere-v1-journal', PAGES = 'riviere-v1-pages', CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches, graine = /[?&]graine=(\d+)/.exec(location.search);
  window.Cahier.habiller(document.body, (J && J.possible && J.actif() || {}).age || 8, 'F', 'francais');      // the common style: letters, sizes and paper follow the age
  var alea = graine ? D.alea(+graine[1]) : Math.random, $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); };
  function brut(k) { try { return JSON.parse(localStorage.getItem(k)); } catch (e) { return null; } } function lire(k) { var v = brut(k); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); return true; } catch (e) { return false; } }
  var memo = { faits: {} }, lu = lire(CLE).faits, lj = lire(JOURNAL), carnet = { muet: lj.muet === true, vus: {} }, pages = brut(PAGES);
  E.L.map(function (x) { return x.id; }).concat('qui', 'page').forEach(function (k) { if (lu && lu[k] === 1) memo.faits[k] = 1; }); E.A.forEach(function (a) { if (lj.vus && lj.vus[a.id] === 1) carnet.vus[a.id] = 1; }); S.muet = carnet.muet;
  pages = (Array.isArray(pages) ? pages : []).filter(function (q) { return q && typeof q.t === 'string' && q.t && E.un(q.m); }).slice(0, 60);
  function insec(t) { return t.replace(/ ([?!:;»%])/g, '\u00a0$1').replace(/« /g, '«\u00a0').replace(/— /g, '—\u00a0'); }
  function el(b, cl, t) { var x = document.createElement(b); if (cl) x.className = cl; if (t) x.textContent = insec(t); return x; }
  function bouton(t, cl, f) { var b = el('button', 'gros ' + (cl || ''), t); b.type = 'button'; b.onclick = f; return b; }
  function nb() { return E.L.filter(function (x) { return memo.faits[x.id]; }).length; } function fait(k) { if (memo.faits[k]) return; memo.faits[k] = 1; garder(CLE, memo); }

  /* ---------- Ondine parle ; neuf : les phrases que la page vient de gagner, dites avant elle ---------- */
  var dernier = '', humeur = '';
  function parler(t) { dernier = t; S.dire(t); }
  function dit(t, h, neuf) { $('#bulle').textContent = insec(t); if ((h || 'content') !== humeur) { humeur = h || 'content'; $('#ami').innerHTML = V.loutre(humeur); } parler((neuf && neuf.length ? neuf.join(' ') + ' ' : '') + t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = carnet.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, carnet); boutonSon(); };

  /* ---------- les dessins : chacun a ses propres noms de dégradés ; les petites images ne sont faites qu'une fois ---------- */
  var dessins = 0, images = {}, tour = 0;
  function propre(s) { var n = '_' + (++dessins); return s.replace(/ id="(\w+)"/g, ' id="$1' + n + '"').replace(/url\(#(\w+)\)/g, 'url(#$1' + n + ')'); }
  function image(id) { return images[id] || (images[id] = '<svg viewBox="0 0 360 300" preserveAspectRatio="xMidYMid slice" aria-hidden="true">' + propre(E.finie(id).svg()) + '</svg>'); }
  function petit(a) { return '<svg viewBox="-50 -50 100 100" aria-hidden="true">' + propre(a.d()) + '</svg>'; }
  var guetteur = window.IntersectionObserver ? new IntersectionObserver(function (l) { l.forEach(function (q) { if (q.isIntersecting) { guetteur.unobserve(q.target); peindre(q.target); } }); }, { rootMargin: '200px' }) : null;
  function peindre(z) { if (z.isConnected && !z.firstChild) z.innerHTML = image(z.dataset.image); } function accrocher(z) { qsa('[data-image]', z).forEach(function (q) { if (guetteur) guetteur.observe(q); else peindre(q); }); }

  function ecran(nom, titre) { tour++; S.taire(); clearTimeout(attente); x = m = null; ferme(); document.body.className = 'cahier e-' + nom; document.body.dataset.ecran = nom; ['accueil', 'escale', 'qui', 'mapage'].forEach(function (k) { $('#' + k).hidden = k !== nom; if (k !== nom && k !== 'escale') $('#' + k).innerHTML = ''; }); $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; $('#titre').textContent = insec(titre); document.body.style.setProperty('--ton', '#2f7f9a'); window.scrollTo(0, 0); }
  function adresse(h) { try { history.replaceState(null, '', location.pathname + location.search + (h ? '#' + h : '')); } catch (e) { /* sans adresse */ } }
  function ferme() { var F = $('#feuille'); F.hidden = true; F.innerHTML = ''; }

  /* ---------- la rivière : elle descend sur un écran debout, elle file vers la droite sur un écran couché ---------- */
  var place = null, x = null, m = null, attente = 0;
  function conseil() { var n = null, l = E.L.filter(function (q) { return !memo.faits[q.id]; }); try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } if (n === null || n === undefined) n = 4; return l.filter(function (q) { return q.niv >= n - 3; })[0] || l[0] || null; }
  function accueil() {
    ecran('accueil', 'La rivière des histoires'); adresse(''); var n = nb(), ici = conseil();
    $('#accueil').innerHTML = '<div id="riviere" tabindex="0" role="group" aria-label="La rivière et ses escales"><div class="eau"><svg id="lit" aria-hidden="true"></svg></div></div><div class="bas"></div>'; var z = $('.eau');
    E.L.forEach(function (q, i) { var b = el('button', 'escale' + (memo.faits[q.id] ? ' faite' : '') + (q === ici ? ' ici' : '')); b.type = 'button'; b.dataset.va = q.id; b.style.setProperty('--ton', q.ton); b.innerHTML = '<span class="rond-image mini" data-image="' + q.id + '"></span>'; if (memo.faits[q.id]) b.innerHTML += '<i class="ok"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.500l4.500 4.500L19 7.500"/></svg></i>'; if (q === ici) b.innerHTML += '<i class="bateau">' + V.loutre('bravo') + '</i>'; b.appendChild(el('b', '', q.court)); b.appendChild(el('small', '', q.quand)); b.onclick = function () { if (!glisse.a) ouvrir(q.id); }; z.appendChild(b);
      E.ailleurs(q.id).forEach(function (a, k) { var c = el('button', 'ile' + (carnet.vus[a.id] ? ' vue' : '')); c.type = 'button'; c.dataset.ile = a.id; c.dataset.i = i; c.dataset.k = k; c.innerHTML = '<span class="rond-image">' + petit(a) + '</span>'; c.appendChild(el('b', '', a.ou.split(',')[0])); c.onclick = function () { if (!glisse.a) ile(a); }; z.appendChild(c); }); });
    var P = el('button', 'escale embouchure'); P.type = 'button'; P.id = 'vers-page'; P.innerHTML = '<span class="rond-image"><svg viewBox="0 0 120 120" aria-hidden="true">' + D.r(0, 0, 120, 120, 0, '#bfe6f7') + D.p('M28 22H78L94 38V100H28Z', '#fffaf0', '#8a7a5a', 3) + D.p('M78 22V38H94', '#efe2c4', '#8a7a5a', 3) + D.p('M38 50H74M38 62H82M38 74H66', '', '#9fb8d0', 4) + D.p('M96 44L64 84L58 96L70 90L102 50Z', '#f5bf3a', '#a8720c', 2.6) + '</svg></span>'; P.appendChild(el('b', '', 'Ma page')); P.appendChild(el('small', '', 'Aujourd’hui')); P.onclick = function () { if (!glisse.a) maPage(); }; z.appendChild(P);
    var B = $('.bas'), t = el('p', ''); t.id = 'compte'; t.setAttribute('role', 'img'); t.setAttribute('aria-label', n + ' escales sur ' + E.L.length); t.innerHTML = '<span style="width:' + 100 * n / E.L.length + '%"></span><b>' + n + ' / ' + E.L.length + '</b>'; B.appendChild(t); var q = bouton('Qui a écrit ça ?', '', function () { qui(); }); q.id = 'vers-qui'; B.appendChild(q); var u = bouton('Ma page', 'un', function () { maPage(); }); u.id = 'versmapage'; B.appendChild(u);
    accrocher(z); $('#riviere').addEventListener('scroll', function () { var F = $('#riviere'); if (F) place = couche() ? F.scrollLeft : F.scrollTop; }); couler(); if (taille) { taille.disconnect(); taille.observe($('#riviere')); }
    dit(n === E.L.length ? 'Tu as descendu toute la rivière ! À toi d’écrire : touche « Ma page ».' : n ? 'Te revoilà ! Le bateau t’attend, mais tu peux aller où tu veux.' : 'Bonjour, je suis Ondine ! Il pleut sur la ville, et chacun le raconte à sa façon. Touche l’image où attend le bateau.');
  }
  function couche() { var F = $('#riviere'); return F && F.clientWidth > F.clientHeight * 1.05; }
  function couler() {
    var F = $('#riviere'), z = $('.eau'), n = E.L.length + 1, L = couche(), W, H, T, s, pas, debut, P = [], i; if (!F) return; F.classList.toggle('couche', L); W = F.clientWidth; H = F.clientHeight; T = L ? H : W; s = Math.round(Math.max(L ? 74 : 104, Math.min(190, T * (L ? 0.38 : 0.36)))); pas = L ? Math.max(s + 24, 182) : s + (T > 500 ? 74 : 86); debut = L ? pas * 0.62 : s * 0.5 + 34;
    z.style.setProperty('--s', s + 'px'); z.style.setProperty('--i', Math.round(Math.max(48, Math.min(96, s * 0.6))) + 'px'); var long = debut + pas * (n - 1) + (L ? pas * 0.62 : s * 0.5 + 74); z.style.width = L ? long + 'px' : '100%'; z.style.height = L ? '100%' : long + 'px';
    var b = qsa('.escale', z);
    for (i = 0; i < n; i++) { var cote = i % 2, a = debut + pas * i, moitie = b[i].offsetHeight / 2, q = L ? (cote ? H - moitie - 4 : moitie + 8) : W * (cote ? 0.73 : 0.27); b[i].style.left = (L ? a : q) + 'px'; b[i].style.top = (L ? q : a + 16) + 'px'; P.push(L ? [a, H * (cote ? 0.4 : 0.6)] : [W * (cote ? 0.42 : 0.58), a]); }
    qsa('.ile', z).forEach(function (c) { var i = +c.dataset.i, k = +c.dataset.k, cote = i % 2, deux = E.ailleurs(E.L[i].id).length > 1, a = debut + pas * i + (deux ? (k ? 0.24 : -0.24) * pas : 0), hi = c.offsetHeight, q = L ? (cote ? hi / 2 + 8 : H - hi / 2 - 6) : W * (cote ? 0.17 : 0.83); c.style.left = (L ? a : q) + 'px'; c.style.top = (L ? q : a) + 'px'; });
    P.unshift(L ? [-60, H * 0.4] : [W * 0.42, -60]); var fin = P[P.length - 1]; P.push(L ? [long + 60, H / 2] : [W / 2, long + 60]); var l = D.ligne(D.souple(P, 14)), v = $('#lit'), larg = Math.max(34, Math.min(92, T * 0.15)), A = D.alea(9), herbe = '', X = L ? long : W, Y = L ? H : long;
    v.setAttribute('width', X); v.setAttribute('height', Y); v.setAttribute('viewBox', '0 0 ' + Math.round(X) + ' ' + Math.round(Y)); for (i = 0; i < long / 26; i++) { var hx = A() * X, hy = A() * Y; herbe += i % 4 ? D.p('M' + D.n(hx) + ' ' + D.n(hy) + 'q-2 -8 -6 -11m6 11q0 -9 1 -14m-1 14q2 -8 7 -10', '', i % 3 ? '#6fae62' : '#8cc47a', 2.6) : D.c(hx, hy, 3.4, ['#fff', '#ffd96a', '#f2a8c0'][i % 3]) + D.c(hx, hy, 1.3, '#d98a1c'); }
    v.innerHTML = herbe + D.p(l, 'none', '#d8c58a', larg + 14) + D.p(l, 'none', '#3f93c4', larg) + D.p(l, 'none', '#62b4de', larg * 0.66) + D.p(l, 'none', '#ffffff', 3, 'class="courant" stroke-dasharray="26 54" opacity=".6"');
    var c = $('.escale.ici'); if (place !== null) { if (L) F.scrollLeft = place; else F.scrollTop = place; } else if (c) { if (L) F.scrollLeft = c.offsetLeft - F.clientWidth * 0.36; else F.scrollTop = c.offsetTop - F.clientHeight * 0.42; }
  }
  var largeur = innerWidth; function remesurer() { if (!$('#riviere')) return; if (Math.abs(innerWidth - largeur) > 60) place = null; largeur = innerWidth; couler(); } window.addEventListener('resize', remesurer); var taille = window.ResizeObserver ? new ResizeObserver(remesurer) : null;
  var glisse = { a: false }; document.addEventListener('pointerdown', function (ev) { var F = ev.target.closest && ev.target.closest('#riviere'); glisse = { a: false }; if (F && ev.pointerType === 'mouse') glisse = { a: false, x: ev.clientX, y: ev.clientY, s: F.scrollLeft, t: F.scrollTop, F: F }; });
  window.addEventListener('pointermove', function (ev) { if (!glisse.F) return; if (Math.abs(ev.clientX - glisse.x) + Math.abs(ev.clientY - glisse.y) > 8) glisse.a = true; if (glisse.a) { glisse.F.scrollLeft = glisse.s - (ev.clientX - glisse.x); glisse.F.scrollTop = glisse.t - (ev.clientY - glisse.y); } }); window.addEventListener('pointerup', function () { glisse.F = null; });
  $('#maison').onclick = function () { accueil(); };

  /* ---------- une escale : on touche, et les mots changent avec l'image ---------- */
  function ouvrir(id) {
    var q = E.un(id); if (!q) return accueil(); ecran('escale', q.nom); x = q; adresse(id); document.body.style.setProperty('--ton', q.ton); m = q.cree({ alea: alea }); $('#feuillet .qui').textContent = insec(q.mouvement ? 'Une page de nous, à la manière d’alors' : 'Ta page'); peinture(); dit(q.dit, 'cherche', m.page().filter(function (t) { return !/▮/.test(t); }));
  }
  function toucher(id) {
    if (!m || m.fini) return; var dansZones = document.activeElement && document.activeElement.closest && document.activeElement.closest('#zones,#outils'), r = m.touche(id); if (!r) return;
    if (r.note) S.note(r.note[0], r.note[1]); else S.bruit(m.fini ? 'juste' : x.id === 'romantique' && id === 'plus' ? 'tonnerre' : x.id === 'surrealiste' ? 'papier' : 'goutte');
    peinture(r.neuf); if (dansZones) { var f = $('#zones button, #outils button'); if (f) f.focus({ preventScroll: true }); } dit(r.bulle, m.fini ? 'bravo' : 'cherche', r.neuf); if (m.fini) finir(); derouler();
  }
  // le début de ce qui vient de s'écrire se voit toujours
  function derouler() { var F = $('#feuillet'), v = $('#page .neuve'); F.scrollTop = v ? Math.min(F.scrollHeight, v.offsetTop - F.offsetTop - 6) : F.scrollHeight; }
  function peinture(neuf) {
    $('#image').innerHTML = '<svg viewBox="0 0 360 300" aria-hidden="true">' + propre(m.svg()) + '</svg>'; var z = $('#zones'), o = $('#outils'), P = $('#page'); z.innerHTML = ''; o.innerHTML = ''; P.innerHTML = '';
    m.zones().forEach(function (q) { var b = el('button'); b.type = 'button'; b.dataset.z = q.id; b.setAttribute('aria-label', q.nom); b.style.cssText = 'left:' + (q.x - q.l / 2) / 3.6 + '%;top:' + (q.y - q.h / 2) / 3 + '%;width:' + q.l / 3.6 + '%;height:' + q.h / 3 + '%'; b.appendChild(el('i')); b.onclick = function () { toucher(q.id); }; z.appendChild(b); });
    m.boutons().forEach(function (q) { var b = bouton(q.nom, 'choix', function () { toucher(q.id); }); b.dataset.z = q.id; if (q.choisi !== undefined) b.setAttribute('aria-pressed', !!q.choisi); o.appendChild(b); });
    m.page().forEach(function (t) { P.appendChild(el('p', neuf && neuf.indexOf(t) >= 0 ? 'neuve' : '', t)); }); derouler();
  }
  function finir() { var o = $('#outils'), q = x, b = bouton(q.mouvement || q.id === 'conteur' ? 'À quoi dit-il non ?' : 'Et après ?', 'un', function () { fiche(q); }); if (q.id === 'fable') b.textContent = insec('À quoi dit-elle non ?'); if (q.id === 'lumieres') b.textContent = insec('À quoi disent-elles non ?'); fait(q.id); b.id = 'vers-fiche'; o.appendChild(b); o.appendChild(bouton('Encore une fois', '', function () { ouvrir(q.id); })); b.focus({ preventScroll: true }); }

  /* ---------- la fiche : à quoi répond cette façon d'écrire, un vrai extrait, et ailleurs ---------- */
  function ligne(cl, t, icone) { var q = el('p', cl); if (icone) q.innerHTML = icone; q.appendChild(el('span', '', t)); return q; }
  var CROIX = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 6l12 12M18 6L6 18"/></svg>', COCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 12.500l4.500 4.500L19 7.500"/></svg>';
  function vignette(id, t) { var f = el('figure', 'mini'); f.innerHTML = '<span class="carre">' + image(id) + '</span>'; f.appendChild(el('figcaption', '', t)); return f; }
  function boite(ton) { var F = $('#feuille'), C = el('div', 'carton'); F.innerHTML = ''; C.style.setProperty('--ton', ton); F.appendChild(C); F.hidden = false; return C; }
  function fiche(q) {
    var i = E.L.indexOf(q), avant = E.L[i - 1], apres = E.L[i + 1], C = boite(q.ton), t = [], v = q.extrait, h = el('h2', '', q.mouvement ? q.mouvement.charAt(0).toUpperCase() + q.mouvement.slice(1) : q.nom); C.appendChild(h); C.appendChild(el('p', 'quand', q.quand)); t.push(h.textContent + ', ' + q.quand + '.');
    if (avant) { var d = el('div', 'duel'); d.appendChild(vignette(avant.id, avant.court)); d.appendChild(el('i', 'fleche')); d.appendChild(vignette(q.id, q.court)); C.appendChild(d); }
    C.appendChild(ligne('non', q.non, CROIX)); C.appendChild(ligne('oui', q.oui, COCHE)); C.appendChild(ligne('idee', q.idee)); t.push(q.non, q.oui, q.idee);
    var c = el('blockquote'); if (v) { c.appendChild(el('small', '', 'Un vrai morceau de livre')); (v.vers || ['« ' + v.t + ' »']).forEach(function (k, j, l) { c.appendChild(el('p', '', l.length > 1 ? (j ? '' : '« ') + k + (j ? ' »' : '') : k)); }); c.appendChild(el('cite', '', v.qui + ', ' + v.ou)); c.appendChild(el('p', 'note', v.note)); t.push('Un vrai morceau de livre, de ' + v.qui + ' : ' + v.t + ' ' + v.note); } else if (q.livre) { c.appendChild(el('small', '', 'Pour lire les vrais livres')); c.appendChild(el('p', 'note', q.livre)); t.push(q.livre); } if (c.firstChild) C.appendChild(c);
    var l = E.ailleurs(q.id); if (l.length) { var z = el('div', 'ailleurs'); z.appendChild(el('b', '', q.id === 'vois' || q.id === 'ressens' ? 'Et ailleurs dans le monde ?' : 'Et ailleurs, vers ce temps-là ?')); l.forEach(function (a) { var b = el('button', 'versile'); b.type = 'button'; b.dataset.ile = a.id; b.innerHTML = petit(a); b.appendChild(el('span', '', a.ou.split(',')[0])); b.onclick = function () { ile(a, q); }; z.appendChild(b); }); C.appendChild(z); }
    var rep = (q.mouvement || q.id === 'conteur' ? 'La page que tu as faite est une imitation, écrite pour ce jeu. ' : '') + 'Les dates sont des repères : sur la rivière, les courants se mêlent, et beaucoup d’auteurs en suivent plusieurs.'; C.appendChild(el('p', 'repere', rep)); t.push(rep, 'Et maintenant : ' + (apres ? 'l’escale suivante' : 'écris ta page') + ' !');
    var o = el('div', 'rang'), s = apres ? bouton('L’escale suivante', 'un', function () { ouvrir(apres.id); }) : bouton('Écrire ma page', 'un', function () { maPage(); }); s.id = 'suite'; o.appendChild(s); o.appendChild(bouton('Écrire à cette manière', '', function () { maPage(q.id); })); o.appendChild(bouton('La rivière', '', function () { accueil(); })); C.appendChild(o); s.focus({ preventScroll: true }); $('#feuille').scrollTop = 0; C.scrollTop = 0; ecouter(C); parler(t.join(' '));
  }
  function ecouter(C) { var b = el('button', 'rond parle'); b.type = 'button'; b.setAttribute('aria-label', 'Réécouter la fiche'); b.innerHTML = $('#redire').innerHTML; b.onclick = function () { S.dire(dernier); }; C.insertBefore(b, C.firstChild); }
  function ile(a, de) {
    var C = boite('#2f8f7a'); carnet.vus[a.id] = 1; garder(JOURNAL, carnet); var i = el('span', 'grande'); i.innerHTML = petit(a); C.appendChild(i); C.appendChild(el('h2', '', a.titre)); C.appendChild(el('p', 'quand', a.ou + ', ' + a.quand)); C.appendChild(el('p', 'idee', a.texte)); var o = el('div', 'rang'), f = bouton(de ? 'Revenir à la fiche' : 'Continuer', 'un', function () { S.taire(); if (de) fiche(de); else { ferme(); var c = $('.ile[data-ile="' + a.id + '"]'); if (c) { c.classList.add('vue'); c.focus({ preventScroll: true }); } } }); f.id = 'fermer'; o.appendChild(f);
    if (a.lien) { var k = el('a', 'gros', a.lien[2]); k.href = '../' + a.lien[0] + '/#' + a.lien[1]; o.appendChild(k); } C.appendChild(o); f.focus({ preventScroll: true }); ecouter(C); parler(a.titre + '. ' + a.ou + ', ' + a.quand + '. ' + a.texte);
  }
  document.addEventListener('keydown', function (ev) { if (ev.key !== 'Escape' || $('#feuille').hidden) return; var f = $('#fermer'); if (f) f.click(); else accueil(); });

  /* ---------- qui a écrit ça ? huit phrases, trois manières ---------- */
  function qui() {
    ecran('qui', 'Qui a écrit ça ?'); adresse('qui'); var l = D.melange(E.L.filter(function (q) { return q.indice; }), alea).slice(0, 8), n = 0; manche();
    function manche() {
      var q = l[n], i = E.L.indexOf(q), autres = D.melange(E.L.filter(function (y) { return y.indice && y !== q && Math.abs(E.L.indexOf(y) - i) > 1; }), alea).slice(0, 2), rate = false, pris = false, Q = $('#qui'); Q.innerHTML = ''; var h = el('p', 'phrase', q.indice); Q.appendChild(h); var c = el('div', 'trois'); Q.appendChild(c); var S2 = el('div', 'rang'); Q.appendChild(S2);
      var tous = D.melange([q].concat(autres), alea); tous.forEach(function (y) { var b = el('button', 'carte'); b.type = 'button'; b.dataset.id = y.id; b.innerHTML = '<span class="carre mini">' + image(y.id) + '</span>'; b.appendChild(el('b', '', y.court)); b.onclick = function () {
        if (pris) return; if (y !== q) { b.disabled = true; S.bruit('non'); if (!rate) { rate = true; note(false); } dit('Pas ici. ' + y.court + ', c’est : ' + y.oui.charAt(0).toLowerCase() + y.oui.slice(1), 'cherche'); return; }
        pris = true; b.classList.add('bon'); S.bruit('juste'); if (!rate) note(true); n++; if (n === l.length) fait('qui'); dit('Oui ! ' + q.car + (n === l.length ? ' Et voilà, huit phrases reconnues !' : ''), 'bravo'); var s = bouton(n === l.length ? 'La rivière' : 'Une autre phrase', 'un', function () { if (n === l.length) accueil(); else manche(); }); s.id = 'autre'; S2.appendChild(s); s.focus({ preventScroll: true }); }; c.appendChild(b); });
      dit('Phrase ' + (n + 1) + ' sur ' + l.length + '. Qui a pu écrire cela : ' + tous.map(function (y, k) { return (k === 2 ? 'ou ' : '') + y.court.charAt(0).toLowerCase() + y.court.slice(1); }).join(', ') + ' ?', 'cherche', [q.indice]);
    }
  }
  function note(juste) { if (J && J.resultat) try { J.resultat(juste); } catch (e) { /* sans joueur */ } }

  /* ---------- ma page : une manière, des morceaux à toucher, et ses propres mots. Tout reste sur l'appareil ---------- */
  var brouillon = null;
  function maPage(id) {
    ecran('mapage', 'Ma page'); adresse('page'); if (!brouillon) brouillon = { m: 'vois', t: '' }; if (E.un(id)) brouillon.m = id; var Z = $('#mapage'), b = brouillon;
    Z.innerHTML = '<div class="tableau"><div class="carre"></div></div><div class="manieres" role="group" aria-label="À la manière de…"></div><div class="bouts"></div><div class="ecrire"><label for="texte">Écris, change, invente :</label><textarea id="texte" maxlength="1200" rows="5" autocomplete="off" spellcheck="false" placeholder="Il pleut sur la ville…"></textarea></div><div class="rang agir"></div><p class="prive"></p><div class="gardees"></div>';
    var T = $('#texte'); T.value = b.t; T.oninput = function () { b.t = T.value; }; $('.prive').textContent = 'Ta page reste sur cet appareil : elle n’est envoyée à personne.';
    E.L.forEach(function (q) { var c = el('button', 'maniere mini'); c.type = 'button'; c.dataset.m = q.id; c.setAttribute('aria-label', q.court); c.innerHTML = '<span class="rond-image">' + image(q.id) + '</span>'; c.appendChild(el('b', '', q.court)); c.onclick = function () { b.m = q.id; manier(); dit((q.mouvement || q.id === 'conteur' ? 'À la manière d’alors : ' : '') + q.court + '. ' + q.oui, 'content'); }; $('.manieres').appendChild(c); });
    function manier() { var q = E.un(b.m); $('#mapage .carre').innerHTML = image(b.m); qsa('.maniere').forEach(function (c) { c.setAttribute('aria-pressed', c.dataset.m === b.m); }); document.body.style.setProperty('--ton', q.ton); var B = $('.bouts'); B.innerHTML = ''; q.bouts.forEach(function (t) { B.appendChild(bouton(t, 'bout', function () { var W = window.Langues; var e = W && W.active ? W.t(t) : t; if (T.value.length + e.length > 1190) return; T.value = b.t = (T.value.replace(/\s+$/, '') + (T.value.trim() ? '\n' : '') + e); T.scrollTop = T.scrollHeight; S.bruit('goutte'); parler(t); })); }); }
    manier(); var a = $('.maniere[aria-pressed="true"]'), M = $('.manieres'); if (a) M.scrollLeft = a.offsetLeft - M.clientWidth / 2 + a.offsetWidth / 2;
    var A = $('.agir'), e = bouton('Écouter ma page', '', function () { if (!b.t.trim()) return dit('Ta page est encore blanche. Touche une phrase, ou écris la tienne.', 'cherche'); lirePage(b.t); }), g = bouton('Garder ma page', 'un', function () { if (!b.t.trim()) return dit('Ta page est encore blanche. Touche une phrase, ou écris la tienne.', 'cherche'); pages.unshift({ m: b.m, t: b.t.trim(), d: new Date().toISOString().slice(0, 10) }); pages = pages.slice(0, 60); var ok = garder(PAGES, pages); fait('page'); brouillon = { m: b.m, t: '' }; b = brouillon; T.value = ''; montrer(); S.bruit('juste'); dit(ok ? 'C’est gardé ! Tu peux en écrire une autre, avec les mêmes choses et une autre manière.' : 'Cet appareil ne veut rien garder : recopie ta page sur un vrai papier !', 'bravo'); }); e.id = 'ecouter'; g.id = 'garder'; A.appendChild(g); A.appendChild(e);
    function montrer() { var G = $('.gardees'); G.innerHTML = ''; if (!pages.length) return; G.appendChild(el('h2', '', pages.length > 1 ? 'Mes pages' : 'Ma première page')); pages.forEach(function (q) { var c = el('article', 'gardee'), t = el('div', 'texte'), r = el('div', 'rang'); t.setAttribute('translate', 'no'); var sup = bouton('Effacer', 'petit', function () { if (sup.dataset.sur) { pages.splice(pages.indexOf(q), 1); garder(PAGES, pages); montrer(); dit('La page est effacée.'); } else { sup.dataset.sur = 1; sup.textContent = insec('Vraiment ?'); dit('Veux-tu vraiment effacer cette page ? Si oui, touche encore.', 'cherche'); } }); c.style.setProperty('--ton', E.un(q.m).ton); c.innerHTML = '<span class="carre mini">' + image(q.m) + '</span>'; q.t.split('\n').forEach(function (k) { var y = document.createElement('p'); t.appendChild(y); y.textContent = k; }); c.appendChild(t); r.appendChild(bouton('Écouter', 'petit', function () { lirePage(q.t); })); r.appendChild(bouton('Reprendre', 'petit', function () { brouillon = { m: q.m, t: q.t }; maPage(); })); r.appendChild(sup); c.appendChild(r); G.appendChild(c); }); }
    montrer(); dit('Il pleut sur la ville… À toi ! Choisis une manière, touche des phrases, ou écris les tiennes.', 'content');
  }
  // la page de l'enfant : jamais par une voix qui passe par Internet
  function lirePage(t) { if (S.muet) return dit('Le son est coupé. Remets-le pour écouter ta page.', 'cherche'); if (!S.dire(t, true)) dit('Cet appareil n’a pas de voix à lui pour lire ta page. Lis-la à quelqu’un que tu aimes !', 'cherche'); }

  function route() { var h = location.hash.slice(1); if (h === 'qui') qui(); else if (h === 'page') maPage(); else if (E.un(h)) ouvrir(h); else accueil(); }
  window.addEventListener('hashchange', function () { var h = location.hash.slice(1); if (h && (!x || x.id !== h)) route(); });
  window.RiviereJeu = { ouvrir: ouvrir, accueil: accueil, qui: qui, page: maPage, conseil: conseil, etat: function () { return { id: x && x.id, fini: !!(m && m.fini), page: m ? m.page() : [], suite: m && !m.fini ? m.suite() : null, faits: Object.keys(memo.faits), vus: Object.keys(carnet.vus), pages: pages.slice(), fiche: !$('#feuille').hidden, dernier: dernier }; } };
  route();
})();
