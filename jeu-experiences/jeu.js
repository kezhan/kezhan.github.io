/* Le labo à la maison : deviner, faire, observer, noter, comprendre, changer une seule chose. Textes dans donnees.js, dessins dans dessins.js.
 * Gardé dans « labo-maison-journal » : { muet, cours: { i, v, d, e, t } (l'expérience commencée), notes: [{ i, v, d: deviné, o: observé, mot, s: traits, t }] }. Rien ne quitte l'appareil.
 * Les points viennent de joueurs/missions.js, quand un parent dit oui. */
(function () {
  'use strict';
  var L = window.Experiences, D = window.Dessins, JR = window.Joueurs, M = window.Missions, CLE = 'labo-maison-journal', $ = function (s) { return document.querySelector(s); }, P = $('#page'), VITE = /[?&]presse/.test(location.search);
  var C = ['#1f2d38', '#e2654b', '#f3b63f', '#3f9b6c', '#4b8fd6', '#8a6bd1'], NOTES = 80, DESSINS = 40, TRAITS = 2500, sorte = '', ecran = '', compte = 0;
  var memo = { muet: false, cours: null, notes: [] };
  window.Cahier.habiller(document.body, (JR && JR.possible && JR.actif() || {}).age || 8, 'F', 'sciences');      // the common style: letters, sizes and paper follow the age
  function une(i) { return L.filter(function (x) { return x.i === i; })[0] || null; }
  function choix(x, v) { return v !== null && x.v[v] && x.v[v][3] || x.c; }
  try { var l = JSON.parse(localStorage.getItem(CLE)); if (l) { memo.muet = !!l.muet; if (Array.isArray(l.notes)) memo.notes = l.notes.filter(function (n) { return n && une(n.i) && n.o >= 0 && n.o < 3 && (n.v === null || une(n.i).v[n.v]); }); if (l.cours && une(l.cours.i) && (l.cours.v === null || une(l.cours.i).v[l.cours.v])) memo.cours = l.cours; } } catch (e) { /* carnet neuf */ }
  function garder() {
    memo.notes = memo.notes.slice(-NOTES); memo.notes.slice(0, -DESSINS).forEach(function (n) { n.s = []; });
    try { localStorage.setItem(CLE, JSON.stringify(memo)); return true; } catch (e) { return false; }
  }
  function esc(t) { return String(t == null ? '' : t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); }
  function propre(h) { return h.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  var voix = null; function choisir() { try { voix = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); })[0] || null; } catch (e) { /* sans voix */ } } choisir(); try { speechSynthesis.addEventListener('voiceschanged', choisir); } catch (e) { /* vieux navigateur */ }
  function taire() { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  var dernier = '';
  function dire(t) { taire(); dernier = t; if (memo.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.93; speechSynthesis.speak(u); } catch (e) { /* on lit */ } }
  window.addEventListener('pagehide', taire); document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); });
  function page(nom, titre, html) { taire(); clearInterval(compte); ecran = nom; P.innerHTML = propre(html); P.scrollTop = 0; $('#titre').textContent = titre; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; P.focus({ preventScroll: true }); }
  function clic(s, f) { P.querySelectorAll(s).forEach(function (b) { b.addEventListener('click', function () { f(b); }); }); }
  function pas(n, k) { var s = ''; for (var i = 0; i < n; i++) s += '<i class="' + (i <= k ? 'la' : '') + '"></i>'; return '<div class="pas" aria-hidden="true">' + s + '</div>'; }
  function quand(t) { return new Date(t).toLocaleDateString('fr-FR', { day: 'numeric', month: 'long' }).replace(/^1 /, '1er '); }
  function fois(i, v) { return memo.notes.filter(function (n) { return n.i === i && (v === undefined || n.v === v); }).length; }
  var GRAND = '<svg viewBox="0 0 60 60" aria-hidden="true"><circle cx="22" cy="14" r="10" fill="#e2654b"/><path d="M6 56V38q0-12 16-12t16 12v18z" fill="#e2654b"/><circle cx="46" cy="30" r="7" fill="#f3b63f"/><path d="M35 56V46q0-8 11-8t11 8v10z" fill="#f3b63f"/></svg>';

  /* ---------- l'accueil ---------- */
  function accueil() {
    var c = memo.cours, x = c && une(c.i);
    page('accueil', 'Le labo à la maison', '<h1 class="c-titre">Des expériences à faire en vrai</h1><p>Devine, essaie, regarde bien, puis note ce que tu as vu. Comme les savants !</p>'
      + (x ? '<button type="button" class="reprise" id="reprise">' + D.etape(x.i, 0) + '<span>Ton expérience t’attend : ' + x.n + '<br><small>Commencée le ' + quand(c.t) + '</small></span></button>' : '')
      + '<div class="tri" role="group" aria-label="Choisir"><button type="button" data-s="">Toutes</button><button type="button" data-s="physique">Physique</button><button type="button" data-s="chimie">Chimie</button><button type="button" data-s="vivant">La vie</button><button type="button" data-s="seul">Sans l’aide d’un grand</button><button type="button" id="carnet">Mon carnet' + (memo.notes.length ? ' (' + memo.notes.length + ')' : '') + '</button></div><div class="grille" id="grille"></div>');
    function peindre() {
      P.querySelectorAll('[data-s]').forEach(function (b) { b.setAttribute('aria-pressed', String(b.dataset.s === sorte)); });
      $('#grille').innerHTML = propre(L.filter(function (y) { return !sorte || y.d === sorte || sorte === 'seul' && !y.g; }).map(function (y) { var n = fois(y.i); return '<button type="button" class="carte" data-i="' + y.i + '">' + D.etape(y.i, y.e.length - 1) + (n ? '<i>' + (n > 1 ? n + ' fois' : 'Fait') + '</i>' : '') + '<b>' + y.n + '</b><span>' + (y.long ? 'À suivre plusieurs ' + (y.i === 'sel' || y.jours ? 'jours' : 'heures') : y.t + ' minutes') + (y.g ? '<br><span class="grand" style="padding:0">Avec un grand</span>' : '') + '</span></button>'; }).join(''));
      clic('[data-i]', function (b) { fiche(une(b.dataset.i)); });
    }
    clic('[data-s]', function (b) { sorte = b.dataset.s; peindre(); }); $('#carnet').onclick = carnet; if (x) $('#reprise').onclick = function () { if (c.e >= x.e.length) observer(x); else if (c.d >= 0) etape(x, c.e || 0); else deviner(x); }; peindre(); dire('Des expériences à faire en vrai. Devine, essaie, regarde bien, puis note ce que tu as vu. ' + (x ? 'Ton expérience t’attend : ' + x.n + '.' : 'Choisis une expérience.'));
  }
  function fiche(x) {
    page('fiche', x.n, '<div class="scene"><div class="image">' + D.etape(x.i, x.e.length - 1, x.n) + '</div><div class="dire">'
      + (x.g ? '<div class="un-grand">' + GRAND + '<div><b>À faire avec un grand</b>' + x.g + '</div></div>' : '') + '<div class="garde">' + x.a + '</div>' + (x.long ? '<p class="petit">' + x.long + '</p>' : '')
      + '<h3>Il te faut</h3><ul class="besoin">' + x.m.map(function (m) { return '<li><button type="button" aria-pressed="false">' + m + '</button></li>'; }).join('') + '</ul><div class="rang"><button type="button" class="c-bouton gros un" id="go">' + (x.g ? 'Le grand est là, on y va !' : 'J’ai tout, on y va !') + '</button></div></div></div>');
    clic('.besoin button', function (b) { var o = b.getAttribute('aria-pressed') !== 'true'; b.setAttribute('aria-pressed', String(o)); if (o) dire(b.textContent); });
    $('#go').onclick = function () { commencer(x, null); }; dire((x.g ? 'À faire avec un grand. ' + x.g + ' ' : '') + x.a + ' Il te faut : ' + x.m.join(', ') + '.');
  }
  function commencer(x, v) { memo.cours = { i: x.i, v: v, d: -1, e: 0, t: Date.now() }; garder(); deviner(x); }

  /* ---------- deviner, faire, observer ---------- */
  function trois(x, v) { var a = choix(x, v), image = a === x.c; return '<div class="trois' + (image ? '' : ' mots') + '">' + a.map(function (t, k) { return '<button type="button" data-k="' + k + '" aria-pressed="false">' + (image ? D.resultat(x.i, k) : '') + '<span>' + t + '</span></button>'; }).join('') + '</div>'; }
  function deviner(x) {
    var c = memo.cours, v = c.v, q = v === null ? x.q : 'On change une seule chose. ' + x.v[v][0] + '. Que va-t-il se passer ?';
    page('deviner', x.n, '<div class="milieu c-page"><h2 class="c-titre">Avant d’essayer, devine</h2><p class="phrase">' + q + '</p>' + trois(x, v) + '<p class="petit">Se tromper n’est pas grave : les savants devinent, puis ils vérifient.</p></div>');
    clic('[data-k]', function (b) { c.d = +b.dataset.k; c.e = 0; garder(); if (v === null) etape(x, 0); else refaire(x); }); dire(q + ' ' + choix(x, v).join(', ou : ') + ' ?');
  }
  function refaire(x) {
    var c = memo.cours, t = 'Refais la même expérience, mais change une seule chose : ' + x.v[c.v][0].charAt(0).toLowerCase() + x.v[c.v][0].slice(1) + '.';
    page('refaire', x.n, '<div class="scene"><div class="image">' + D.etape(x.i, x.e.length - 1) + '</div><div class="dire"><p class="phrase">' + t + '</p>' + (x.g ? '<div class="un-grand">' + GRAND + '<div><b>Toujours avec un grand</b></div></div>' : '') + '<div class="rang"><button type="button" class="c-bouton second gros" id="revoir">Revoir les étapes</button><button type="button" class="c-bouton gros un" id="vu">C’est fait !</button></div></div></div>');
    $('#revoir').onclick = function () { etape(x, 0); }; $('#vu').onclick = function () { c.e = x.e.length; garder(); observer(x); }; dire(t);
  }
  function etape(x, n) {
    var c = memo.cours, e = x.e[n], fin = n === x.e.length - 1, reste = (e[1] || 0) * 60, au = 0; c.e = n; garder();
    page('etape', x.n, '<div class="scene"><div class="image">' + D.etape(x.i, n, e[0]) + '</div><div class="dire">' + pas(x.e.length, n) + '<p class="phrase">' + e[0] + '</p>' + (reste ? '<div class="minute"><output id="reste"></output><button type="button" class="c-bouton second gros" id="compter">Compter ' + e[1] + ' minutes</button></div>' : '') + '<div class="rang"><button type="button" class="c-bouton second gros" id="avant">Avant</button><button type="button" class="c-bouton second gros" id="redire">Écouter</button><button type="button" class="c-bouton gros un" id="suite">' + (fin ? 'J’ai regardé !' : 'C’est fait') + '</button></div></div></div>');
    $('#avant').onclick = function () { if (n) etape(x, n - 1); else deviner(x); }; $('#redire').onclick = function () { dire(e[0]); }; $('#suite').onclick = function () { if (!fin) { etape(x, n + 1); return; } c.e = x.e.length; garder(); observer(x); };
    if (reste) $('#compter').onclick = function () { au = Date.now() + reste * (VITE ? 20 : 1000); this.hidden = true; clearInterval(compte); var f = function () { var s = Math.max(0, Math.round((au - Date.now()) / 1000)); if (!$('#reste')) return; $('#reste').textContent = Math.floor(s / 60) + ' : ' + String(100 + s % 60).slice(1); if (!s) { clearInterval(compte); $('#reste').textContent = 'C’est prêt !'; dire('C’est prêt ! Viens voir.'); } }; f(); compte = setInterval(f, 500); };
    dire(e[0]);
  }
  function observer(x) {
    var c = memo.cours, v = c.v;
    page('observer', x.n, '<div class="milieu c-page"><h2 class="c-titre">Qu’est-ce que tu as vu ?</h2><p>Note ce que tu as vraiment vu, même si c’est une surprise.</p>' + trois(x, v) + '<div class="rang">' + (x.long ? '<button type="button" class="c-bouton second gros" id="tard">Pas encore, je reviendrai</button>' : '') + '<button type="button" class="c-bouton second gros" id="encore">Je refais pour vérifier</button></div></div>');
    clic('[data-k]', function (b) { noter(x, +b.dataset.k); }); if (x.long) $('#tard').onclick = accueil; $('#encore').onclick = function () { if (v === null) etape(x, 0); else refaire(x); }; dire('Qu’est-ce que tu as vu ? ' + choix(x, v).join(', ou : ') + ' ?');
  }

  /* ---------- noter : quelques mots et un dessin, gardés sur l'appareil ---------- */
  function traits(s, cl) { return '<svg viewBox="0 0 400 300" role="img" aria-label="Mon dessin">' + (s || []).map(function (t) { return '<polyline points="' + t.slice(1).map(function (n) { return +n || 0; }).join(' ') + '" fill="none" stroke="' + (C[t[0]] || C[0]) + '" stroke-width="7" stroke-linecap="round" stroke-linejoin="round"/>'; }).join('') + '</svg>'; }
  function noter(x, o) {
    var S = [], enCours = null, coul = 0, T, ctx, total = 0;
    page('noter', x.n, '<div class="c-page"><h2 class="c-titre">Dans mon carnet</h2><div class="noter"><div><canvas id="toile" width="800" height="600" aria-label="Dessine ce que tu as vu"></canvas><div class="crayons">' + C.map(function (c, k) { return '<button type="button" data-c="' + k + '" style="background:' + c + '" aria-label="Couleur ' + (k + 1) + '" aria-pressed="' + (k === 0) + '"></button>'; }).join('') + '<button type="button" class="mot" id="defaire">Effacer un trait</button></div></div><div><p>Tu as vu : <b>' + choix(x, memo.cours.v)[o] + '</b></p><p>Dessine-le. Et si tu veux, écris quelques mots, ou demande à un grand de les écrire.</p><input id="mot" maxlength="140" autocomplete="off" aria-label="Quelques mots" placeholder="J’ai vu que…"><div class="rang"><button type="button" class="c-bouton gros un" id="garder">Je garde</button></div></div></div></div>');
    T = $('#toile'); ctx = T.getContext('2d'); ctx.lineCap = ctx.lineJoin = 'round'; ctx.lineWidth = 14;
    function peindre() { ctx.clearRect(0, 0, 800, 600); S.forEach(function (t) { ctx.strokeStyle = C[t[0]]; ctx.beginPath(); ctx.moveTo(t[1] * 2, t[2] * 2); for (var i = 1; i < t.length; i += 2) ctx.lineTo(t[i] * 2, t[i + 1] * 2); ctx.stroke(); }); }
    // la toile peut être étirée (16/9 sur un petit écran couché) : chaque axe a son échelle
    function ou(e) { var r = T.getBoundingClientRect(); return [Math.max(0, Math.min(400, Math.round((e.clientX - r.left) / r.width * 400))), Math.max(0, Math.min(300, Math.round((e.clientY - r.top) / r.height * 300)))]; }
    T.addEventListener('pointerdown', function (e) { if (enCours || total > TRAITS) return; e.preventDefault(); try { T.setPointerCapture(e.pointerId); } catch (x2) { /* tant pis */ } enCours = [coul].concat(ou(e)); enCours.push(enCours[1], enCours[2]); S.push(enCours); peindre(); });
    T.addEventListener('pointermove', function (e) { if (!enCours) return; var p = ou(e), n = enCours.length; if (Math.abs(p[0] - enCours[n - 2]) + Math.abs(p[1] - enCours[n - 1]) < 4 || total > TRAITS) return; enCours.push(p[0], p[1]); total++; peindre(); }); ['pointerup', 'pointercancel'].forEach(function (k) { T.addEventListener(k, function () { enCours = null; }); });
    clic('[data-c]', function (b) { coul = +b.dataset.c; P.querySelectorAll('[data-c]').forEach(function (z) { z.setAttribute('aria-pressed', String(z === b)); }); }); $('#defaire').onclick = function () { S.pop(); peindre(); };
    $('#garder').onclick = function () { var c = memo.cours, n = { i: x.i, v: c.v, d: c.d, o: o, mot: $('#mot').value.trim(), s: S, t: Date.now() }; memo.notes.push(n); memo.cours = null; if (!garder()) { n.s = []; garder(); } comprendre(x, n); }; dire('Dessine ce que tu as vu.');
  }

  /* ---------- comprendre, montrer à un grand, changer une chose ---------- */
  function comprendre(x, n) {
    var v = n.v === null ? null : x.v[n.v], ok = v ? v[1] : x.ok, a = choix(x, n.v), suite = 1, j = JR && JR.possible ? JR.actif() : null, id = 'labo/' + x.i + (v ? '-' + (n.v + 1) : ''),
      verdict = n.o !== ok ? 'Tiens ! D’habitude, on voit plutôt : « ' + a[ok].charAt(0).toLowerCase() + a[ok].slice(1) + ' ». Une petite chose a peut-être changé. Cherche laquelle, et recommence.' : n.d === n.o ? 'Tu avais deviné juste !' : 'Une surprise ! Tu avais deviné autre chose, et tu as vérifié. C’est comme cela qu’on apprend.';
    page('comprendre', x.n, '<div class="milieu c-page"><p class="verdict' + (n.o === ok && n.d === n.o ? '' : ' sur') + '">' + verdict + '</p><h2>Pourquoi ?</h2><div id="pourquoi"></div><div class="rang"><button type="button" class="c-bouton second gros" id="plus">Encore plus loin</button><a class="c-bouton second gros" href="../' + x.j[0] + '/">' + x.j[1] + '</a><a class="c-bouton second gros" href="../univers/#x:' + x.i + '">À quoi ça ressemble ?</a></div><div id="points" style="margin:18px 0"></div><h3>Change une seule chose, et recommence</h3><div class="variantes">' + x.v.map(function (y, k) { return '<button type="button" data-v="' + k + '" class="c-etiquette' + (fois(x.i, k) ? ' fait' : '') + '">' + y[0] + '</button>'; }).join('') + '</div><div class="rang"><button type="button" class="c-bouton second gros" id="fini">J’ai fini</button></div></div>');
    function dit(t) { var p = document.createElement('p'); p.className = 'explique'; p.innerHTML = propre(t); $('#pourquoi').appendChild(p); }
    dit(v ? v[2] : x.p[0]); if (v) suite = 0; $('#plus').onclick = function () { var t = x.p[suite++]; dit(t); dire(t); if (suite >= x.p.length) this.hidden = true; $('#pourquoi').lastChild.scrollIntoView({ block: 'nearest', behavior: VITE ? 'auto' : 'smooth' }); };
    clic('[data-v]', function (b) { commencer(x, +b.dataset.v); }); $('#fini').onclick = accueil; dire(verdict + ' ' + (v ? v[2] : x.p[0]));
    var z = $('#points');
    if (!j || !M) { z.innerHTML = propre('<p class="garde">Montre ton carnet à un grand et raconte-lui.' + (JR && JR.possible ? ' Pour gagner des points, <a href="../joueurs/">choisis d’abord ton personnage</a>.' : '') + '</p>'); return; }
    var deja = M.une(j.id, id), p = deja && deja.fois ? 5 : 15, fait = M.essayer(j.id, id, x.n + (v ? ' (' + (n.v === 0 ? 'première' : 'deuxième') + ' variante)' : ''), (v ? v[0] + '. ' : '') + 'J’ai vu : ' + a[n.o].charAt(0).toLowerCase() + a[n.o].slice(1) + '.' + (n.mot ? ' « ' + n.mot + ' »' : ''), n.d === n.o ? 1 : 3);
    z.innerHTML = propre('<p class="garde">' + (fait ? 'Bravo, savant ! Raconte ton expérience à un grand : quand il dira oui, tu gagneras ' + p + ' points.' : deja && deja.attend ? 'Cette expérience attend déjà le oui d’un grand. Raconte-la-lui !' : 'Il y a déjà beaucoup de choses à montrer. Va d’abord voir un grand.') + ' <a href="../joueurs/parents.html">Je suis un grand</a></p>');
  }
  function carnet() {
    page('carnet', 'Mon carnet', '<div class="milieu c-page"><h1 class="c-titre">Mon carnet de savant</h1>' + (memo.notes.length ? memo.notes.map(function (n, k) { var x = une(n.i), a = choix(x, n.v); return '<div class="fiche">' + (n.s && n.s.length ? traits(n.s) : D.etape(x.i, 0)) + '<div><h3>' + x.n + '</h3><p class="petit">Le ' + quand(n.t) + (n.v === null ? '' : '. ' + x.v[n.v][0]) + '</p><p>J’avais deviné : ' + (a[n.d] || '?') + '</p><p>J’ai vu : <b>' + a[n.o] + '</b></p>' + (n.mot ? '<p><q translate="no">' + esc(n.mot) + '</q></p>' : '') + '<div class="rang"><button type="button" class="c-bouton second gros" data-refaire="' + k + '">Refaire</button></div></div></div>'; }).reverse().join('') : '<p>Ton carnet est vide. Fais une première expérience !</p>') + '</div>'); dire('Mon carnet de savant. ' + (memo.notes.length ? memo.notes.slice().reverse().slice(0, 3).map(function (n) { var x = une(n.i); return x.n + '. J’ai vu : ' + choix(x, n.v)[n.o] + '.'; }).join(' ') : 'Ton carnet est vide. Fais une première expérience !'));
    clic('[data-refaire]', function (b) { fiche(une(memo.notes[+b.dataset.refaire].i)); });
  }
  $('#maison').onclick = accueil; $('#reecouter').onclick = function () { if (memo.muet) $('#son').onclick(); dire(dernier); }; var son = $('#son'); son.setAttribute('aria-pressed', String(memo.muet)); son.onclick = function () { memo.muet = !memo.muet; son.setAttribute('aria-pressed', String(memo.muet)); garder(); taire(); };
  window.Labo = { etat: function () { return { ecran: ecran, memo: memo }; } }; accueil(); var h = une(location.hash.slice(1)); if (h) fiche(h);
})();
