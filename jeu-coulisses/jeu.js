/* Les coulisses : ce qu'il y a derrière un livre ou un univers que l'on aime. Une étagère ; un dossier ouvert (donnees.js) en portes, chacune une activité (activites.js) puis des questions ; et les livres de l'enfant, avec une enquête à mener.
 * Gardé dans « coulisses-v1 » : { muet, fait: { 'pokemon/insectes': 1, 'pokemon/insectes/q': 1 } } ; et dans « coulisses-v1-journal » : { livres: [{ id, t, a, s: [sujets], r: { code: texte }, d }], betes: [{ n, d }] }, que l'enfant écrit lui-même et qui ne rapporte rien. Tout reste sur l'appareil. */
(function () {
  'use strict';
  var K = window.Coulisses, Pl = window.Planche, JR = window.Joueurs, CLE = 'coulisses-v1', $ = function (s) { return document.querySelector(s); }, P = $('#page'), arret = null, ecran = '', ou = null, livre = null;
  var memo = { muet: false, fait: {} }, J = { livres: [], betes: [] };
  function lire(k) { try { var l = JSON.parse(localStorage.getItem(k)); return l && typeof l === 'object' && !Array.isArray(l) ? l : {}; } catch (e) { return {}; } }
  (function () { var l = lire(CLE), q = lire(CLE + '-journal'); memo.muet = l.muet === true; if (l.fait && typeof l.fait === 'object' && !Array.isArray(l.fait)) memo.fait = l.fait; if (Array.isArray(q.livres)) J.livres = q.livres.filter(function (x) { return x && x.t && typeof x.t === 'string'; }).map(function (x) { return { id: x.id || 1, t: x.t, a: String(x.a || ''), s: Array.isArray(x.s) ? x.s : [], r: x.r && typeof x.r === 'object' ? x.r : {}, d: +x.d || 0 }; }); if (Array.isArray(q.betes)) J.betes = q.betes.filter(function (x) { return x && typeof x.n === 'string' && /^[0-3]{256}$/.test(x.d); }); })();
  function garder() { try { localStorage.setItem(CLE, JSON.stringify(memo)); localStorage.setItem(CLE + '-journal', JSON.stringify(J)); } catch (e) { /* tant pis */ } }
  function reussi(k) { if (!memo.fait[k]) { memo.fait[k] = 1; garder(); } } function juste(v) { if (JR && JR.resultat) JR.resultat(v); }
  function esc(t) { return String(t == null ? '' : t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); }
  function propre(h) { return h.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  var voix = null, dernier = ''; function choisirVoix() { try { voix = speechSynthesis.getVoices().filter(function (v) { return /^fr/i.test(v.lang); })[0] || null; } catch (e) { /* sans voix */ } } choisirVoix(); try { speechSynthesis.addEventListener('voiceschanged', choisirVoix); } catch (e) { /* vieux navigateur */ }
  function taire() { try { speechSynthesis.cancel(); } catch (e) { /* rien */ } }
  function dire(t) { taire(); dernier = t; if (memo.muet || document.hidden || !window.SpeechSynthesisUtterance) return; try { var u = new SpeechSynthesisUtterance(t); u.lang = 'fr-FR'; if (voix) u.voice = voix; u.rate = 0.93; speechSynthesis.speak(u); } catch (e) { /* on lit */ } }
  window.addEventListener('pagehide', taire); document.addEventListener('visibilitychange', function () { if (document.hidden) taire(); });
  function page(nom, titre, html) { taire(); if (arret) { arret(); arret = null; } ecran = nom; document.body.dataset.ecran = nom; P.style.setProperty('--c', ou ? ou.c : '#6a3d8f'); P.innerHTML = propre(html); P.scrollTop = 0; $('#titre').textContent = titre; $('#maison').hidden = nom === 'accueil'; $('#retour').hidden = nom !== 'accueil'; P.focus({ preventScroll: true }); }
  function clic(s, f) { [].forEach.call(P.querySelectorAll(s), function (b) { b.addEventListener('click', function () { f(b); }); }); }
  function porteFaite(d, p) { return !!memo.fait[d.i + '/' + p.i + '/q']; }

  function accueil() {
    ou = null; livre = null; page('accueil', 'Les coulisses', '<h1>Qu’y a-t-il derrière ce que tu aimes ?</h1><div class="etage">' + K.DOSSIERS.map(function (d) { var n = d.portes.filter(function (p) { return porteFaite(d, p); }).length; return '<button type="button" class="dossier" data-d="' + d.i + '">' + Pl(d.d) + '<b>' + d.n + '</b><span>' + d.dit + '</span><em class="points" aria-label="' + n + ' portes sur ' + d.portes.length + '">' + d.portes.map(function (p) { return '<i class="' + (porteFaite(d, p) ? 'la' : '') + '"></i>'; }).join('') + '</em></button>'; }).join('')
      + '<div class="biblio"><h2>Mes livres</h2><p>Un livre lu ? Mène l’enquête : son auteur, ses secrets, et ce que tu en penses.</p><div class="dos">' + J.livres.map(function (l, i) { return '<button type="button" data-l="' + i + '" style="--k:' + ['#c4541c', '#1a6796', '#96377f', '#2b7a4b', '#7657c4'][i % 5] + '"><b></b></button>'; }).join('') + '<button type="button" class="ajout" id="ajout"><b>+ Un livre</b></button></div></div></div>' + (J.betes.length ? '<h3>Mes créatures</h3><div class="vitrine">' + J.betes.map(function (b) { return '<figure><img alt="" src="' + window.Vignette(b.d) + '"><figcaption>' + esc(b.n) + '</figcaption></figure>'; }).join('') + '</div>' : ''));
    [].forEach.call(P.querySelectorAll('[data-l] b'), function (b, i) { b.textContent = J.livres[i].t; });
    clic('[data-d]', function (b) { dossier(K.DOSSIERS.filter(function (d) { return d.i === b.dataset.d; })[0]); }); clic('[data-l]', function (b) { fiche(J.livres[+b.dataset.l]); }); $('#ajout').onclick = nouveau; dire('Qu’y a-t-il derrière ce que tu aimes ?');
  }
  function dossier(d) {
    ou = d; page('dossier', d.n, '<h1>' + d.dit + '</h1><div class="portes">' + d.portes.map(function (p, i) { return '<button type="button" data-p="' + i + '"' + (porteFaite(d, p) ? ' class="fait"' : '') + '>' + Pl(p.d) + '<b>' + p.n + '</b><span>' + p.dit + '</span></button>'; }).join('') + '</div><p class="petit">' + d.note + '</p>'); clic('[data-p]', function (b) { porte(d, d.portes[+b.dataset.p]); }); dire(d.dit + ' Choisis une porte.');
  }
  function porte(d, p) {
    ou = d; page('porte', p.n, ''); var o = { dire: dire, juste: juste, bete: function (b) { J.betes.unshift(b); J.betes = J.betes.slice(0, 24); garder(); }, fini: function (t, bas, mot) { reussi(d.i + '/' + p.i); mot(t); bas.innerHTML = '<button type="button" class="gros un" id="suite">Et derrière ?</button>'; $('#suite').onclick = function () { question(d, p, 0); }; $('#suite').scrollIntoView({ block: 'nearest' }); } }; arret = window.Activites[p.jeu](P, p, o) || null;
  }
  function question(d, p, k) {
    var q = p.questions[k], r = [0, 1, 2], t = (k * 5 + p.i.length) % 3, rate = 0, der = k === p.questions.length - 1; while (t--) r.push(r.shift());
    page('question', p.n, '<div class="scene"><div class="image">' + Pl(q.d) + '</div><div><p class="phrase">' + q.q + '</p><div class="reps">' + r.map(function (i) { return '<button type="button" data-r="' + i + '">' + q.r[i] + '</button>'; }).join('') + '</div><div id="bilan"></div></div></div>'); dire(q.q + ' ' + r.map(function (i) { return q.r[i]; }).join(', ou : ') + ' ?');
    clic('[data-r]', function (b) {
      if (b.disabled) return; if (+b.dataset.r) { b.disabled = true; b.className = 'rate'; if (++rate === 1) juste(false); dire('Non. Cherche encore.'); return; } b.className = 'juste'; if (!rate) juste(true); [].forEach.call(P.querySelectorAll('[data-r]'), function (z) { z.disabled = true; if (z !== b) z.className = 'rate'; });
      if (der) reussi(d.i + '/' + p.i + '/q'); var i = d.portes.indexOf(p), n = d.portes.filter(function (x, m) { return m > i && !porteFaite(d, x); })[0] || d.portes.filter(function (x) { return !porteFaite(d, x); })[0];
      $('#bilan').innerHTML = propre('<p class="explique">' + q.e + '</p><div class="rang">' + (der ? (n ? '<button type="button" class="gros un" id="suite">' + n.n + '</button>' : '') + '<button type="button" class="gros' + (n ? '' : ' un') + '" id="tout">Toutes les portes</button>' + p.suite.map(function (g) { return '<a class="gros" href="../' + g[0] + '/">' + g[1] + '</a>'; }).join('') : '<button type="button" class="gros un" id="suite">Question suivante</button>') + '</div>'); var s = $('#suite'), a = $('#tout'); if (s) s.onclick = function () { if (der) porte(d, n); else question(d, p, k + 1); }; if (a) a.onclick = function () { dossier(d); }; (s || a).scrollIntoView({ block: 'nearest' }); dire(q.e);
    });
  }

  /* les livres de l'enfant */
  function nouveau() {
    var s = []; livre = null; page('nouveau', 'Un livre', '<h1>Quel livre as-tu lu ?</h1><div class="form"><label>Son titre<input type="text" id="t" maxlength="80" autocomplete="off"></label><label>Son auteur, si tu le sais<input type="text" id="a" maxlength="60" autocomplete="off"></label><h3>On y trouve…</h3><div class="choix" id="sujets">' + K.SUJETS.map(function (x) { return '<button type="button" data-s="' + x[0] + '" aria-pressed="false">' + x[1] + '</button>'; }).join('') + '</div><div class="rang"><button type="button" class="gros un" id="ok">Commencer l’enquête</button></div></div>');
    clic('[data-s]', function (b) { var i = s.indexOf(b.dataset.s); if (i < 0) s.push(b.dataset.s); else s.splice(i, 1); b.setAttribute('aria-pressed', String(i < 0)); }); $('#ok').onclick = function () { var t = $('#t').value.trim(); if (!t) { $('#t').focus(); dire('Écris d’abord son titre.'); return; } var l = { id: Date.now(), t: t, a: $('#a').value.trim(), s: s, r: {}, d: Date.now() }; J.livres.push(l); garder(); fiche(l); }; dire('Quel livre as-tu lu ?');
  }
  function fiche(l) {
    livre = l; ou = null; var jeux = []; l.s.forEach(function (c) { K.SUJETS.forEach(function (x) { if (x[0] === c) jeux = jeux.concat(x[2]); }); });
    page('fiche', 'Mon enquête', '<h1 id="h"></h1><p id="par"></p><div class="enquete">' + K.ENQUETE.map(function (q, i) { return '<button type="button" data-q="' + i + '"' + (l.r[q.c] ? ' class="fait"' : '') + '><b>' + q.q + '</b><span></span></button>'; }).join('') + '</div>' + (jeux.length ? '<h3>Ce livre mène à…</h3><div class="rang">' + jeux.slice(0, 6).map(function (g) { return '<a class="gros" href="../' + g[0] + '/">' + g[1] + '</a>'; }).join('') + '</div>' : '') + '<div class="rang"><button type="button" class="ote" id="ote">Enlever ce livre</button></div>');
    $('#h').textContent = l.t; $('#par').textContent = l.a ? 'De ' + l.a : 'Qui l’a écrit ? À toi de trouver.'; [].forEach.call(P.querySelectorAll('[data-q] span'), function (e, i) { e.textContent = l.r[K.ENQUETE[i].c] || ''; }); clic('[data-q]', function (b) { repondre(l, K.ENQUETE[+b.dataset.q]); });
    $('#ote').onclick = function () { if (!this.dataset.sur) { this.dataset.sur = 1; this.textContent = 'Vraiment ? Touche encore'; return; } J.livres = J.livres.filter(function (x) { return x !== l; }); garder(); accueil(); }; dire(l.t + '. Choisis une question.');
  }
  function repondre(l, q) { page('repondre', 'Mon enquête', '<div class="form"><p class="phrase">' + q.q + '</p><p>' + q.aide + '</p><textarea id="r" rows="5" maxlength="600" aria-label="Ta réponse"></textarea><div class="rang"><button type="button" class="gros un" id="ok">Garder</button></div><p class="petit">Tu peux dire ta réponse à un grand, qui l’écrit pour toi. Elle reste sur cet appareil.</p></div>'); $('#r').value = l.r[q.c] || ''; $('#ok').onclick = function () { var t = $('#r').value.trim(); if (t) l.r[q.c] = t; else delete l.r[q.c]; garder(); fiche(l); }; dire(q.q + ' ' + q.aide); }

  $('#maison').onclick = function () { if (ecran === 'repondre' && livre) fiche(livre); else if ((ecran === 'porte' || ecran === 'question') && ou) dossier(ou); else accueil(); };
  $('#reecouter').onclick = function () { if (memo.muet) $('#son').onclick(); dire(dernier); }; var son = $('#son'); son.setAttribute('aria-pressed', String(memo.muet)); son.onclick = function () { memo.muet = !memo.muet; son.setAttribute('aria-pressed', String(memo.muet)); garder(); taire(); };
  window.Etagere = { etat: function () { return { ecran: ecran, memo: memo, journal: J }; }, porte: function (i) { var d = K.DOSSIERS[0]; porte(d, d.portes.filter(function (p) { return p.i === i; })[0]); } };
  accueil(); var h = location.hash.slice(1), d0 = K.DOSSIERS.filter(function (d) { return d.i === h; })[0]; if (d0) dossier(d0);
})();
