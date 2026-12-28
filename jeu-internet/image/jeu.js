/* L’œil qui enquête : l’accueil (la main aux cinq questions), une carte à la fois, la feuille de fin, et « En vrai ».
 * Les cartes sont dans cartes.js et musee.js, les calculs dans optique.js, les dessins dans dessins.js. Voix et animaux : jeu-village ; chouette : l’internet malin.
 * Gardé sur l’appareil : internet-malin-v1-image { faits: { carte: 1 } } (joueurs.js en fait des points) ; internet-malin-v1-image-journal { muet }.
 * Tout est ouvert. Ce qui brille suit le niveau (Joueurs.difficulte), jamais affiché. Un pari n’est jamais compté faux ; une question ratée garde sa place, avec un conseil. */
(function () {
  'use strict';
  var D = window.Dessins, G = window.Epreuves, C = window.Cartes, O = window.Optique, H = window.Chouette, S = window.Son, J = window.Joueurs, M = window.Missions, CLE = 'internet-malin-v1-image', JOURNAL = CLE + '-journal', VITE = /[?&]presse/.test(location.search), graine = /[?&]graine=(\d+)/.exec(location.search);
  if (graine) O.source = O.alea(+graine[1]);
  var $ = function (s) { return document.querySelector(s); }, qsa = function (s, z) { return [].slice.call((z || document).querySelectorAll(s)); }, insec = D.insec;
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' && !Array.isArray(v) ? v : {}; } catch (e) { return {}; } }
  function garder(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }
  var memo = { faits: {} }, lu = lire(CLE).faits; C.liste.forEach(function (x) { if (lu && lu[x.id] === 1) memo.faits[x.id] = 1; }); S.muet = lire(JOURNAL).muet === true;
  function v(f, e, Z) { return typeof f === 'function' ? f(e, Z) : f; }
  function niveau() { var n = null; try { n = J && J.difficulte ? J.difficulte() : null; } catch (e) { /* sans joueur */ } return n === undefined ? null : n; }
  document.body.insertAdjacentHTML('afterbegin', D.defs() + G.defs());

  /* ---------- la chouette parle ---------- */
  var dernier = '', humeur = '';
  function visage(h) { h = { bravo: 'joie', cherche: '', content: '' }[h]; if (h === undefined) h = ''; if (h !== humeur || !$('#ami').innerHTML) { humeur = h; $('#ami').innerHTML = H.tete(h); } }
  function dit(t, h, plus) { dernier = t + (plus ? ' ' + plus : ''); $('#bulle').textContent = insec(t); visage(h); S.dire(dernier); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function boutonSon() { $('#son').setAttribute('aria-pressed', S.muet); $('#son').setAttribute('aria-label', S.muet ? 'Remettre le son' : 'Couper le son'); } boutonSon();
  $('#son').onclick = function () { S.muet = !S.muet; if (S.muet) S.taire(); garder(JOURNAL, { muet: S.muet }); boutonSon(); };

  /* ---------- l’accueil : la main ---------- */
  var DITS = { paume: ['Toute la main', '#ffb35c'], musee: ['Le petit musée : histoires vraies', '#d8597f'] }; G.QUESTIONS.forEach(function (q) { DITS[q.id] = [q.nom, q.c]; });
  var doigt = 'autour';
  function du(q) { return C.liste.filter(function (x) { return x.q === q; }).sort(function (a, b) { return a.niv - b.niv; }); }
  function fait(id) { return !!memo.faits[id]; }
  // une carte de chaque doigt d’abord, au niveau de l’enfant ; les grandes enquêtes quand trois doigts ont servi
  function conseil() {
    var n = niveau(); if (n === null) n = 7; var l = C.liste.filter(function (x) { return !fait(x.id); }); if (!l.length) return null;
    var sus = G.QUESTIONS.filter(function (q) { return du(q.id).some(function (x) { return fait(x.id); }); }).length;
    function prix(x) { var d = x.niv - n; return (d > 1 ? d * 3 : Math.abs(d)) + (x.q === 'paume' ? (sus < 3 ? 9 : -2) : x.q === 'musee' ? 3 : du(x.q).some(function (y) { return fait(y.id); }) ? 2.5 : 0) + (x.q === 'autour' ? -0.5 : 0); }
    return l.sort(function (a, b) { return prix(a) - prix(b); })[0];
  }
  function dessinerAccueil(ici) {
    var a = document.activeElement, f = a && a.dataset && a.dataset.g; ici = ici || conseil(); var q = DITS[doigt];
    $('#accueil').innerHTML = '<div id="plan"><svg viewBox="0 4 360 298" role="group" aria-label="La main aux cinq questions">' + G.main(doigt, function (k) { return du(k).map(function (x) { return fait(x.id); }); }) + '</svg></div><div id="cote"><div id="lieu" style="--ton:' + q[1] + '"><h2>' + insec(q[0]) + '</h2><div class="cartes">' + du(doigt).map(function (x) { return '<button type="button" class="carte' + (x === ici ? ' ici' : '') + '" data-va="' + x.id + '"><svg viewBox="-30 -26 60 52" class="icone" aria-hidden="true">' + x.ico() + '</svg><b>' + insec(x.titre) + '</b>' + (fait(x.id) ? '<i class="etoile" role="img" aria-label="déjà fait"></i>' : '') + '</button>'; }).join('') + '</div></div>'
      + '<div class="portes"><button type="button" class="porte" id="musee" aria-pressed="' + (doigt === 'musee') + '"><svg viewBox="-22 -22 44 44" aria-hidden="true">' + G.ICO.musee() + '</svg><span>Le petit musée</span></button><button type="button" class="porte vrai" id="envrai"><svg viewBox="-22 -22 44 44" aria-hidden="true">' + G.ICO.vrai() + '</svg><span>En vrai</span></button></div></div>';
    qsa('[data-va]').forEach(function (b) { b.onclick = function () { ouvrir(b.dataset.va); }; }); $('#musee').onclick = function () { choisir('musee'); }; $('#envrai').onclick = enVrai;
    qsa('#plan [data-g]').forEach(function (g) { g.onclick = function () { choisir(g.dataset.g); }; g.onkeydown = function (ev) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); choisir(g.dataset.g); } }; if (f && g.dataset.g === f) g.focus({ preventScroll: true }); });
  }
  function choisir(q) { doigt = q; S.bruit('pose'); dessinerAccueil(); dit(DITS[q][0] + '.', '', du(q).map(function (x) { return x.titre; }).join(' ; ') + '.'); var z = $('#lieu'); if (z.getBoundingClientRect().bottom > innerHeight) z.scrollIntoView({ block: 'end' }); }
  function accueil() {
    quitter(); var ici = conseil(), nb = Object.keys(memo.faits).length; if (ici) doigt = ici.q; document.body.className = 'e-accueil'; document.body.dataset.ecran = 'accueil'; $('#stand').hidden = true; $('#accueil').hidden = false; $('#maison').hidden = true; $('#retour').hidden = false; $('#titre').textContent = 'L’œil qui enquête'; $('#points').innerHTML = '';
    if (location.hash) history.replaceState(null, '', location.pathname + location.search); dessinerAccueil(ici); scrollTo(0, 0);
    dit(!ici ? 'Tu as tout vu ! Refais ce que tu veux : les images changent.' : nb ? 'Ta main d’enquêteur est là. Touche la carte qui brille, ou un autre doigt.' : 'Une image peut être vraie et tromper quand même ! Ta main a cinq questions. Touche un doigt, ou la carte qui brille.', nb ? 'bravo' : '');
  }
  $('#maison').onclick = accueil;

  /* ---------- une carte ---------- */
  var x = null, e = null, k = 0, essais = 0, tour = 0, verrou = false, figee = null, tire = null;
  function quitter() { tour++; S.taire(); x = null; tire = null; verrou = false; $('#feuille').hidden = true; $('#feuille').innerHTML = ''; }
  function apres(ms, f) { var ici = tour; setTimeout(function () { if (ici === tour) f(); }, VITE ? Math.min(ms, 20) : ms); }
  var Z = { dire: function (t, h) { dit(t, h || 'cherche'); }, bruit: S.bruit };
  function etape() { return x && x.etapes[k]; }
  function entrer() { var q = etape(); essais = 0; figee = null; if (q.debut) q.debut(e); if (q.choix) figee = O.melange(v(q.choix, e).map(function (t, i) { return [t, i]; })); else if (q.pari) figee = v(q.pari, e).map(function (t, i) { return [t, i]; }); }
  function aussi() { var q = etape(), t = q.aussi ? v(q.aussi, e) : ''; return (t + (figee ? ' Au choix : ' + figee.map(function (z) { return z[0]; }).join(' ; ou : ') + '.' : '')).trim(); }
  function ouvrir(id) {
    var y = C.un(id); if (!y) return accueil(); quitter(); x = y; doigt = x.q; e = x.init(niveau()); e.pari = null; k = 0;
    document.body.className = 'e-stand'; document.body.dataset.ecran = id; $('#accueil').hidden = true; $('#stand').hidden = false; $('#maison').hidden = false; $('#retour').hidden = true; $('#titre').textContent = insec(x.titre); history.replaceState(null, '', '#' + id); entrer(); tout(); scrollTo(0, 0); dit(v(etape().dit, e), 'cherche', aussi());
  }
  function scene() {
    var z = $('#scene'), a = document.activeElement, f = a && z.contains(a) && a.dataset ? (a.dataset.p ? '[data-p="' + a.dataset.p + '"]' : '[data-g="' + a.dataset.g + '"]') : null, i = x.q === 'musee' && e.livre !== false && C.IMAGES[x.image];
    z.innerHTML = '<svg viewBox="0 0 360 300" role="group" aria-label="' + insec(x.titre + (i ? '. ' + i.titre : '')) + '">' + x.scene(e) + '</svg>'; z.classList.toggle('montrer', !!(etape() && etape().touche));
    qsa('[data-g]', z).forEach(function (g) { if (!(etape() && etape().touche) && !x.enquete) { g.removeAttribute('tabindex'); g.removeAttribute('role'); g.removeAttribute('aria-label'); } }); var fige = !etape() || !!(etape().choix || etape().touche); z.classList.toggle('fige', fige); if (fige) qsa('[data-p]', z).forEach(function (g) { g.removeAttribute('tabindex'); g.removeAttribute('role'); g.removeAttribute('data-p'); });
    if (f) { f = z.querySelector(f); if (f) f.focus({ preventScroll: true }); }
  }
  function bouton(t, cl, f) { var b = document.createElement('button'); b.type = 'button'; b.className = 'gros ' + (cl || ''); b.textContent = insec(t); b.onclick = f; return b; }
  function outils() {
    var z = $('#outils'), q = etape(), a = document.activeElement, ici = a && z.contains(a) ? a.textContent : ''; z.innerHTML = ''; if (!q) return;
    var rang = document.createElement('div'); rang.className = 'rang';
    if (figee) { if (figee.some(function (t) { return t[0].length > 21; })) rang.className += ' longues'; figee.forEach(function (t) { var b = bouton(t[0], q.choix ? 'reponse' : 'parier', function () { if (q.choix) repondre(t[1], b); else parier(t[1], b); }); b.dataset.n = t[1]; rang.appendChild(b); }); z.appendChild(rang); return; }
    if (x.doigts && q.si) { var d = document.createElement('div'); d.className = 'doigts'; x.doigts(e).forEach(function (o) { var b = document.createElement('button'); b.type = 'button'; b.className = 'doigt' + (o.vu ? ' vu' : '') + (o.ici ? ' ici' : ''); b.style.setProperty('--c', o.c); b.dataset.doigt = o.k; b.innerHTML = '<svg viewBox="-22 -22 44 44" aria-hidden="true">' + o.ico() + '</svg><span>' + insec(o.nom) + '</span>'; b.onclick = function () { if (verrou) return; S.bruit('pose'); o.f(e, Z); agir(); }; d.appendChild(b); }); z.appendChild(d); }
    if (x.outils && !q.touche) { var l = x.outils(e); if (l.some(function (o) { return o.nom.length > 21; })) rang.className += ' longues'; l.forEach(function (o) { rang.appendChild(bouton(o.nom, o.cl, function () { if (verrou) return; S.bruit('pose'); o.f(e, Z); agir(); })); }); if (rang.firstChild) z.appendChild(rang); }
    if (ici) qsa('button', z).some(function (b) { if (b.textContent === ici) { b.focus({ preventScroll: true }); return true; } });
  }
  function points() { var z = $('#points'), n = x.etapes.length; z.setAttribute('aria-label', 'Étape ' + Math.min(k + 1, n) + ' sur ' + n); z.innerHTML = x.etapes.map(function (_, i) { return '<i class="' + (i < k ? 'fait' : i === k ? 'ici' : '') + '"></i>'; }).join(''); }
  function tout() { scene(); outils(); points(); }
  function agir() { if (!x) return; scene(); outils(); var q = etape(); if (!verrou && q && q.si && q.si(e)) suivre(v(q.oui, e), true); }
  function parier(i, b) { if (verrou) return; e.pari = i; b.classList.add('mis'); S.bruit('pose'); suivre('C’est noté !', true); }
  function noter(juste) { if (J && J.resultat) try { J.resultat(juste); } catch (z) { /* sans joueur */ } }
  function repondre(n, b) {
    if (verrou) return; var q = etape(); essais++; if (essais === 1) noter(n === 0);
    if (n === 0) { b.classList.add('bon'); qsa('#outils .gros').forEach(function (y) { y.disabled = true; }); S.bruit('juste'); suivre(v(q.oui, e)); return; }
    b.classList.add('faux'); b.disabled = true; S.bruit('non'); dit(v(q.non, e), 'cherche');
  }
  function montrer(g) {
    var q = etape(), id = g.dataset.g; if (verrou || !q) return; if (!q.touche) { if (x.tape && q.si) { x.tape(e, id, Z); agir(); } return; }
    var b = q.touche(e, id, Z); if (b === null) { scene(); return; } essais++; if (essais === 1 && !q.libre) noter(b);
    if (!b) { S.bruit('non'); dit(v(q.non, e), 'cherche'); return; } if (q.bon) q.bon(e, id); S.bruit('juste'); scene(); suivre(v(q.oui, e));
  }
  function suivre(oui, vite) {
    verrou = true; k++; points(); visage('bravo');
    if (k < x.etapes.length) { if (vite) { S.bruit('droit'); avancer(oui); } else apres(700, function () { avancer(oui); }); return; }
    if (!fait(x.id)) { memo.faits[x.id] = 1; garder(CLE, memo); } dit(oui, 'bravo'); apres(Math.max(1900, 900 + oui.length * 70), fin);
  }
  function avancer(oui) { verrou = false; entrer(); tout(); dit(oui + ' ' + v(etape().dit, e), 'bravo', aussi()); }

  /* ---------- le doigt, la souris, le clavier ---------- */
  function point(ev) { var s = $('#scene > svg'), m = s.getScreenCTM().inverse(), q = s.createSVGPoint(); q.x = ev.clientX; q.y = ev.clientY; q = q.matrixTransform(m); return { x: q.x, y: q.y }; }
  function depart(id) { var d = x.depart ? x.depart(e, id) : e.f && e.f.l ? { f: { x: e.f.x, y: e.f.y, l: e.f.l } } : { d: e.d, a: e.a, m: e.m, y0: e.y }; return d; }
  $('#scene').addEventListener('pointerdown', function (ev) {
    if (!x || verrou || tire) return; var g = ev.target.closest('[data-p]'), q; if (!g || !x.bouge || !etape() || etape().choix) return; ev.preventDefault(); try { this.setPointerCapture(ev.pointerId); } catch (z) { /* vieux navigateur */ } q = point(ev); tire = depart(g.dataset.p); tire.id = g.dataset.p; tire.doigt = ev.pointerId; tire.x = q.x; tire.y = q.y; this.classList.add('tire'); S.bruit('enleve');
  });
  var attend = 0; $('#scene').addEventListener('pointermove', function (ev) { if (!tire || ev.pointerId !== tire.doigt) return; var q = point(ev); x.bouge(e, tire.id, q, tire); if (!attend) attend = requestAnimationFrame(function () { attend = 0; if (x) scene(); }); });
  function lacher(ev) { if (!tire || ev && ev.pointerId !== tire.doigt) return; var id = tire.id; tire = null; $('#scene').classList.remove('tire'); if (!x) return; if (x.lache) x.lache(e, id, Z); agir(); }
  $('#scene').addEventListener('pointerup', lacher); $('#scene').addEventListener('pointercancel', lacher);
  $('#scene').addEventListener('touchstart', function (ev) { if (ev.cancelable && ev.target.closest('[data-p]') && etape() && !etape().choix) ev.preventDefault(); }, { passive: false });      // sinon, après un glisser rapide, Chrome croit à un élan et avale le toucher suivant
  $('#scene').addEventListener('click', function (ev) { var g = ev.target.closest('[data-g]'); if (g && x) montrer(g); });
  $('#scene').addEventListener('keydown', function (ev) {
    var g = ev.target.closest && ev.target.closest('[data-g], [data-p]'); if (!g || !x) return; if (g.dataset.g) { if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); montrer(g); } return; }
    var w = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, -1], ArrowDown: [0, 1] }[ev.key]; if (!w || verrou || !x.bouge || etape().choix) return; ev.preventDefault(); var d = depart(g.dataset.p), q = x.pas || (ev.shiftKey ? 2 : 10); d.x = 0; d.y = 0; x.bouge(e, g.dataset.p, { x: w[0] * q, y: w[1] * q }, d); if (x.lache) x.lache(e, g.dataset.p, Z); agir();
  });

  /* ---------- la fin : ce qu’on retient, des questions à retourner, un essai en vrai ---------- */
  function feuille(s) { var F = $('#feuille'); F.innerHTML = '<div class="carton">' + s + '</div>'; F.hidden = false; F.scrollTop = 0; }
  function liens(l) { return '<div class="liens">' + l.map(function (q) { return '<a href="' + q[0] + '">' + insec(q[1]) + '</a>'; }).join('') + '</div>'; }
  function fin() {
    var y = x, n = niveau(), petit = n !== null && n < 6, l = petit ? y.plus.slice(0, 1) : y.plus, s = conseil(), i = C.IMAGES[y.image], geant = y.vrai === 'photos';
    feuille('<div class="haut">' + H.tete('joie') + '<h2>' + insec(y.retenir) + '</h2></div><div class="retourner">' + l.map(function (c) { return '<button type="button" class="tourne" aria-expanded="false"><b>' + insec(c[0]) + '</b><span hidden>' + insec(c[1]) + '</span></button>'; }).join('') + '</div>' + (i ? '<p class="credit">' + insec(i.credit) + ' <a href="' + i.page + '" target="_blank" rel="noopener">La page de l’image</a></p>' : '') + '<p class="chezsoi"><b>En vrai</b>' + insec(geant ? 'Fais un géant, puis un tout petit, avec le même jouet.' : y.vrai) + '</p>' + (petit ? '' : liens(y.liens)) + '<div class="rang"><button type="button" class="gros" id="fermer">La main</button>' + (geant ? '<button type="button" class="gros" id="faireVrai">Le faire en vrai</button>' : '') + (s ? '<button type="button" class="gros un" id="apres">Encore une</button>' : '') + '</div>');
    S.bruit('juste'); S.dire(y.retenir + ' ' + l.map(function (c) { return c[0]; }).join(' ')); dernier = y.retenir;
    qsa('.tourne').forEach(function (b, j) { b.onclick = function () { var o = b.getAttribute('aria-expanded') !== 'true', z = b.querySelector('span'); b.setAttribute('aria-expanded', o); z.hidden = !o; S.bruit('pose'); if (o) S.dire(l[j][1]); else S.taire(); }; });
    qsa('.liens a[href^="#"]').forEach(function (a) { a.onclick = function (ev) { ev.preventDefault(); ouvrir(a.getAttribute('href').slice(1)); }; });
    $('#fermer').onclick = accueil; if (s) $('#apres').onclick = function () { ouvrir(s.id); }; if (geant) $('#faireVrai').onclick = enVrai; ($('#apres') || $('#fermer')).focus({ preventScroll: true });
  }

  /* ---------- en vrai : un jouet, deux photos ---------- */
  function enVrai() {
    quitter(); var PRES = { ami: 'chat', tAmi: 120, dAmi: 600, objet: 'dino', t: 40, d: 100 }, LOIN = { ami: 'chat', tAmi: 120, dAmi: 300, objet: 'dino', t: 20, d: 280 }, joueur = null; try { joueur = J && J.actif && J.actif(); } catch (z) { /* sans joueur */ }
    function im(s) { return '<svg viewBox="0 0 200 118" aria-hidden="true">' + s + '</svg>'; }
    var P = [['Choisis un jouet, et quelqu’un qui veut bien être sur la photo.', im(D.dedans().replace(/y="236"/, 'y="96"').replace(/y="230"/, 'y="90"') + D.a(60, 104, G.dino(), 0.66) + D.hab('chat', 140, 106, 0.86, 'content2'))], ['Le géant : le jouet tout près de l’appareil, la personne loin.', im(G.viseur(PRES, 6, 6, 188, 106))], ['Le minuscule : le jouet loin de l’appareil, la personne tout près.', im(G.viseur(LOIN, 6, 6, 188, 106))], ['Montre les deux photos à la famille. Qui devine la ruse ?', im(G.table() + D.a(56, 112, D.bete('ours', 'oh'), 0.9) + D.a(144, 112, D.bete('souris', 'bravo'), 0.86) + D.a(100, 34, D.fiche(44, 34)) + D.x(100, 42, 24, '?'))]];
    feuille('<div class="haut">' + H.tete('joie') + '<h2>Un jouet, deux photos</h2></div><div class="pas">' + P.map(function (q, i) { return '<div>' + q[1] + '<p><b>' + (i + 1) + '.</b> ' + insec(q[0]) + '</p></div>'; }).join('') + '</div><p class="chezsoi"><b>À faire avec un grand</b>' + insec('Demande avant de photographier quelqu’un, et avant de montrer sa photo. Il peut dire non. Les photos restent à la maison.') + '</p><p id="etatVrai" aria-live="polite"></p><div class="rang"><button type="button" class="gros" id="fermer">La main</button>' + (joueur && M && M.essayer ? '<button type="button" class="gros un" id="faitVrai">Je l’ai fait !</button>' : '') + '</div>');
    dernier = 'Un jouet, deux photos. ' + P.map(function (q) { return q[0]; }).join(' ') + ' À faire avec un grand.'; S.dire(dernier); $('#fermer').onclick = accueil;
    if ($('#faitVrai')) $('#faitVrai').onclick = function () { var ok = M.essayer(joueur.id, 'labo/image-geant', 'Un jouet, deux photos', 'Le même jouet, géant puis minuscule. La famille devine.', 0); this.disabled = true; var t = ok ? 'Bravo ! Un parent dira oui dans son espace, et tes points arriveront.' : 'C’est déjà demandé : un parent doit dire oui.'; $('#etatVrai').textContent = insec(t); S.bruit('juste'); S.dire(t); };
  }
  window.Oeil = { etat: function () { return { x: x && x.id, k: k, e: e, etape: etape(), verrou: verrou }; }, conseil: conseil };
  function parAdresse() { var id = location.hash.slice(1); if (C.un(id)) ouvrir(id); else if (id === 'envrai') { accueil(); enVrai(); } else accueil(); }
  addEventListener('hashchange', parAdresse); parAdresse();
})();
