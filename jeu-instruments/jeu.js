/* Le kiosque des instruments : les écrans et le jeu. La théorie est dans musique.js, les chansons dans chansons.js (tirées de partitions/).
 * Gardé sur l'appareil :
 *   instruments-v1          { etoiles: { 'xylo-frere_jacques-n1': 3 } } : ce qui est réussi (joueurs.js en fait des points)
 *   instruments-v1-journal  les réglages : son, langue des paroles, sorte de flûte, dernière chanson et dernier niveau de chaque instrument
 * Deux façons de jouer : la chanson attend l'enfant (il se trompe sans rien perdre), ou elle avance toute seule (niveaux « en rythme », et « Écouter »). */
(function () {
  'use strict';
  var M = window.Musique, D = window.Dessins, S = window.Son, C = window.Chansons, JR = window.Joueurs, CLE = 'instruments-v1', JOURNAL = 'instruments-v1-journal';
  var PRESSE = /[?&]presse/.test(location.search) ? 3 : 1, CALME = window.matchMedia && matchMedia('(prefers-reduced-motion: reduce)').matches;
  var $ = function (s) { return document.querySelector(s); }, tous = function (s, d) { return [].slice.call((d || document).querySelectorAll(s)); }, page = $('#page'), feuille = $('#feuille');
  function esc(t) { return String(t).replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/"/g, '&quot;'); }
  function insec(t) { return t.replace(/ ([?!:;»])/g, '\u00a0$1').replace(/« /g, '«\u00a0'); }
  function objet(x) { return x && typeof x === 'object' && !Array.isArray(x) ? x : {}; }
  function lire(k) { try { return objet(JSON.parse(localStorage.getItem(k))); } catch (e) { return {}; } }
  function ecrire(k, v) { try { localStorage.setItem(k, JSON.stringify(v)); } catch (e) { /* on joue sans mémoire */ } }

  /* ---------- la mémoire ---------- */
  var LANGUES = { fr: 'Français', en: 'English', de: 'Deutsch', it: 'Italiano', lb: 'Lëtzebuergesch', zh: '中文' };
  var etoiles = {}, J = (function (l) { return { muet: !!l.muet, langue: LANGUES[l.langue] ? l.langue : '', allemande: !!l.allemande, ou: objet(l.ou) }; })(lire(JOURNAL));
  (function (e) { Object.keys(e).forEach(function (k) { if (e[k] === 1 || e[k] === 2 || e[k] === 3) etoiles[k] = e[k]; }); })(objet(lire(CLE).etoiles));
  function garder() { ecrire(JOURNAL, J); }
  function cle(ins, c, k) { return ins + '-' + c.id + '-n' + (k + 1); }
  function total(ins) { return Object.keys(etoiles).reduce(function (n, k) { return n + (k.indexOf(ins + '-') === 0 ? etoiles[k] : 0); }, 0); }
  function trouver(ins, id) { var l = M.chansons(ins, C); return l.filter(function (c) { return c.id === id; })[0] || l.filter(function (c) { return c.id === 'au_clair_de_la_lune'; })[0] || l[0]; }
  S.muet = J.muet;
  document.body.insertAdjacentHTML('afterbegin', D.defs()); $('#decor').innerHTML = D.decor();

  /* ---------- Mimi parle : la bulle et la voix disent la même chose ---------- */
  var dernier = '';
  function dit(t, humeur, silencieux) { dernier = t; var b = $('#bulle'), m = $('#mimi'); if (b) b.textContent = insec(t); if (m) m.innerHTML = D.mimi(humeur || ''); if (!silencieux) S.dire(t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function sonBouton() { $('#son').setAttribute('aria-pressed', J.muet); $('#son').setAttribute('aria-label', J.muet ? 'Remettre le son' : 'Couper le son'); } sonBouton();
  $('#son').onclick = function () { J.muet = S.muet = !J.muet; if (J.muet) { S.taire(); S.silence(); } else S.ouvrir(); garder(); sonBouton(); };
  // un instrument répond quand le doigt se pose, pas quand il se lève ; plusieurs doigts à la fois sont permis
  function poser(b, f) { var t = -1e9; b.addEventListener('pointerdown', function (e) { if (e.button) return; t = performance.now(); f(e); }); b.addEventListener('click', function (e) { if (performance.now() - t > 700) f(e); t = -1e9; }); }

  /* ---------- l'accueil : trois instruments, un toucher et l'on joue ---------- */
  var G = null;      // la partie en cours
  function accueil() {
    arreter(); G = null; S.silence(); fermer(); document.body.className = 'e-accueil'; $('#maison').hidden = $('#choix').hidden = true; $('#retour').hidden = false;
    page.innerHTML = '<div class="tete"><div id="mimi" aria-hidden="true"></div><div><h1>Le kiosque des instruments</h1><p id="bulle"></p></div></div><div class="trois">' + M.INSTRUMENTS.map(function (i) { var n = total(i.id); return '<button type="button" class="ins" data-i="' + i.id + '"><span class="im">' + D.vignette(i.id) + '</span><b>' + i.nom + '</b><span class="nb">' + D.etoile(n > 0) + (n || 'Joue !') + '</span></button>'; }).join('') + '</div><p class="note">39 chansons du monde. Les sons sont fabriqués par l’ordinateur&nbsp;: un vrai instrument sonne encore mieux.</p>';
    tous('.ins').forEach(function (b) { b.onclick = function () { S.ouvrir(); entrer(b.dataset.i); }; }); dit('Choisis un instrument : le xylophone, la batterie, ou la flûte à bec !', 'chante');
  }
  $('#maison').onclick = accueil;

  /* ---------- entrer dans un instrument : on peut jouer aussitôt ---------- */
  function entrer(ins, id, k) {
    var ou = objet(J.ou[ins]), N = M.instrument(ins).niveaux, c = trouver(ins, id || ou.c); if (k === undefined) k = ou.k >= 0 && ou.k < N.length ? Math.floor(ou.k) : 0;
    J.ou[ins] = { c: c.id, k: k }; garder(); fermer(); arreter(); S.silence();
    G = { ins: ins, c: c, k: k, N: N[k], P: M.partie(ins, c, k), ton: ins === 'flute' && N[k].long === 'debut' ? M.decalage(c) : 0, trous: '00000000' }; dresser(); recommencer(); dit((c.origine === 'fr' ? c.titre + '. ' : '') + G.N.dit + (G.N.tempo ? ' Touche : c’est parti !' : ''));
  }
  function dresser() {
    document.body.className = 'e-jeu i-' + G.ins + (G.N.lire === 'portee' ? ' portee' : '') + (G.N.tempo ? ' tempo' : ''); $('#maison').hidden = $('#choix').hidden = false; $('#retour').hidden = true;
    $('#chanson').innerHTML = '<span class="emo" aria-hidden="true">' + G.c.dessin + '</span><b>' + esc(G.c.titre) + '</b><i aria-hidden="true">▾</i>'; $('#chanson').setAttribute('aria-label', 'Chanson : ' + G.c.titre + '. Changer');
    $('#niveau').innerHTML = '<span class="rang">' + (G.k + 1) + '</span><b>' + G.N.nom + '</b><i aria-hidden="true">▾</i>'; $('#niveau').setAttribute('aria-label', 'Niveau ' + (G.k + 1) + ', ' + G.N.nom + '. Changer');
    page.innerHTML = '<div id="ruban" aria-hidden="true"><div class="trait"></div>' + (G.N.lire === 'portee' ? D.cle() : '') + '<div id="bande"></div></div><div id="scene"><div id="cote"><div id="mimi" aria-hidden="true"></div><p id="bulle"></p></div>' + ({ xylo: xylo, batterie: batterie, flute: flute })[G.ins]() + '</div><button type="button" id="partir" hidden>' + D.signe('joue') + 'C’est parti !</button>';
    boutonEcouter(); ruban(); brancher(); $('#partir').onclick = function () { S.ouvrir(); S.taire(); defiler(false); };
  }
  function boutonEcouter() { var b = $('#demo'), en = !!(G && G.auto); b.innerHTML = D.signe(en ? 'stop' : 'note') + '<b>' + (en ? 'Arrêter' : 'Montre-moi') + '</b>'; b.setAttribute('aria-label', en ? 'Arrêter la chanson' : 'Montre-moi la chanson'); }
  $('#demo').onclick = function () { if (!G) return; S.ouvrir(); S.taire(); if (G.auto) { arreter(); S.silence(); recommencer(); return; } arreter(); S.silence(); recommencer(); if (G.ins === 'flute') dit('Écoute, et regarde les doigts. Tu as une vraie flûte ? Joue en même temps !', 'chante', true); defiler(true); };

  /* ---------- le ruban : ce qui vient ---------- */
  function langue() { return J.langue || (LANGUES[G.c.origine] ? G.c.origine : 'fr'); }
  function ruban() {
    var x = 0, h = '', syl = G.c.paroles[langue()].split(' '), p = G.N.lire === 'portee', b = G.ins === 'batterie'; G.x = [];
    $('#ruban').className = b ? 'coups' : p ? 'lignes' : '';
    G.P.forEach(function (n, i) {
      var s = b ? '' : M.syllabe(syl[n.i] || '_'), a = b ? null : M.note(n.m), large = Math.max(b ? 40 : 44, n.d * 42, s.length * (langue() === 'zh' ? 20 : 9) + 12); G.x.push(x + large / 2);
      if (b) h += '<div class="n" style="left:' + x + 'px;width:' + large + 'px">' + n.p.split('').map(function (q) { return '<i class="p-' + q + '"></i>'; }).join('') + '</div>';
      else if (p) h += '<div class="n" style="left:' + x + 'px;width:' + large + 'px">' + D.noteEcrite(M.degre(n.m), n.d) + '<span>' + esc(s) + '</span></div>';
      else h += '<div class="n" style="left:' + x + 'px;width:' + large + 'px"><i style="--c:' + a.c + '">' + a.nom + (a.haut ? '<sup>+</sup>' : '') + '</i><span lang="' + langue() + '">' + esc(s) + '</span></div>';
      x += large;
    });
    G.large = x; $('#bande').innerHTML = h; G.el = tous('#bande .n');
  }
  function glisser(x, vite) { var b = $('#bande'); if (!b) return; b.style.transition = vite || CALME ? 'none' : 'transform .22s ease-out'; b.style.transform = 'translateX(' + (-x).toFixed(1) + 'px)'; }

  /* ---------- les trois instruments ---------- */
  function xylo() {
    return '<div class="xylo">' + '<span class="rail h"></span><span class="rail b"></span>' + M.NOTES.slice(0, 8).map(function (n, i) { return '<button type="button" class="lame" data-m="' + n.m + '" style="--c:' + n.c + ';--i:' + i + '" aria-label="' + M.dire(n.m) + '"><i></i><b>' + n.nom + (n.haut ? '<sup>+</sup>' : '') + '</b><i></i></button>'; }).join('') + '<span id="maillet" aria-hidden="true"></span></div>';
  }
  function batterie() {
    return '<div class="kit"><svg viewBox="0 0 320 240" aria-hidden="true">' + D.batterie() + '</svg>' + ['g', 'c', 't', 'h', 'y'].map(function (p) { var z = D.ZONES[p]; return '<button type="button" class="piece" data-p="' + p + '" style="--c:' + M.PIECES[p].c + ';left:' + (z[0] - z[2]) / 3.2 + '%;top:' + (z[1] - z[2]) / 2.4 + '%;width:' + z[2] / 1.6 + '%;height:' + z[2] / 1.2 + '%" aria-label="' + M.PIECES[p].nom + '"><b>' + M.PIECES[p].nom + '</b></button>'; }).join('') + '</div>';
  }
  function couche() { return window.innerWidth > window.innerHeight; }
  function flute() {
    var l = couche(), t = ''; D.PLACES.forEach(function (p, i) { t += '<button type="button" class="trou' + (i ? '' : ' pouce') + (i > 3 ? ' d' : '') + (i > 5 ? ' double' : '') + '" data-t="' + i + '" style="--p:' + p + '%" aria-pressed="false" aria-label="Trou ' + i + ', ' + M.DOIGTS[i] + '"><i>' + (i > 5 ? '<u></u><u></u>' : '<u></u>') + '</i><b>' + (i || 'pouce') + '</b></button>'; });
    return '<div class="flute ' + (l ? 'couchee' : 'debout') + '">' + D.flute(!l) + t + '</div><button type="button" id="souffle">' + D.signe('souffle') + '<b>Souffle</b><span id="entendu"></span></button>';
  }
  var tourne = 0; window.addEventListener('resize', function () { clearTimeout(tourne); tourne = setTimeout(function () { var f = $('.flute'); if (G && f && f.classList.contains('couchee') !== couche()) { var t = dernier, i = G.i, tr = G.trous; if (G.marche) { arreter(); recommencer(); i = 0; } dresser(); G.trous = tr; G.i = i; dit(t, '', true); montrer(true); } }, 150); });
  function brancher() {
    tous('.lame').forEach(function (b) { poser(b, function () { jouerNote(+b.dataset.m); }); }); tous('.piece').forEach(function (b) { poser(b, function () { frapper(b.dataset.p); }); });
    tous('.trou').forEach(function (b) { poser(b, function () { boucher(+b.dataset.t); }); }); if ($('#souffle')) poser($('#souffle'), souffler);
  }
  document.addEventListener('keydown', function (e) {
    if (e.key === 'Escape' && !feuille.hidden) { fermer(); return; } if (!G || !feuille.hidden || e.repeat || e.ctrlKey || e.metaKey || e.altKey) return; var k = e.key.toLowerCase(), n = /^\d$/.test(k) ? +k : -1;
    if (G.ins === 'xylo' && n >= 1 && n <= 8) jouerNote(M.NOTES[n - 1].m); if (G.ins === 'flute' && n >= 0 && n <= 7) boucher(n); if (G.ins === 'flute' && k === 's') souffler();
    if (G.ins === 'batterie') { var p = { f: 'g', j: 'c', k: 'h', t: 't', y: 'y' }[k]; if (p) frapper(p); }
  });
  function eclat(b, cl) { if (!b) return; b.classList.remove(cl); void b.offsetWidth; b.classList.add(cl); }
  function maillet(b, main) { var m = $('#maillet'); if (!m || !b) return; m.className = main === 'g' ? 'g' : 'd'; m.style.left = b.offsetLeft + b.offsetWidth / 2 + 'px'; m.style.top = b.offsetTop + b.offsetHeight * 0.52 + 'px'; eclat(m, 'tape'); }

  /* ---------- la chanson attend l'enfant ---------- */
  function recommencer() { if (!G) return; G.i = 0; G.bons = 0; G.faute = false; G.aide = false; G.manque = ''; G.fini = false; G.el.forEach(function (e) { e.className = 'n'; }); if (G.ins === 'flute') { G.trous = '00000000'; } $('#partir').hidden = !G.N.tempo; montrer(true); }
  function accord(a, d, duree, v) { S.accord((a[2] + G.ton + 24) % 12, a[3].map(function (x) { return (x + G.ton + 24) % 12; }), d, duree, v); }
  function seconde(n) { return n * 60 / G.c.tempo; }
  function montrer(vite) {      // la note à jouer : sur le ruban, et sur l'instrument si le niveau l'éclaire
    var n = G.P[G.i], lit = n && !G.marche && !G.N.tempo && (G.N.lumiere || G.aide); if (!G.marche) glisser(n ? G.x[G.i] : G.large, vite);
    G.el.forEach(function (e, i) { e.classList.toggle('ici', i === G.i && !G.marche); });
    if (G.ins === 'xylo') { tous('.lame').forEach(function (b) { b.classList.toggle('brille', !!lit && +b.dataset.m === n.m); }); if (lit && G.N.mains) { var b = $('.lame.brille'), m = $('#maillet'); m.className = n.main + ' pret'; m.style.left = b.offsetLeft + b.offsetWidth / 2 + 'px'; m.style.top = b.offsetTop + b.offsetHeight * 0.52 + 'px'; } }
    if (G.ins === 'batterie') { if (n && !G.manque) G.manque = n.p; tous('.piece').forEach(function (b) { b.classList.toggle('brille', !!lit && G.manque.indexOf(b.dataset.p) >= 0); }); }
    if (G.ins === 'flute') trous(lit ? M.trous(n.m, J.allemande) : '');
  }
  function reussi() {      // la bonne note : elle s'éteint, la suivante s'éclaire
    var n = G.P[G.i], e = G.el[G.i]; e.classList.add(G.faute ? 'aide' : 'bon'); if (!G.faute) G.bons++; if (G.ins !== 'batterie') G.c.accords.forEach(function (a) { if (a[0] >= n.t - 0.01 && a[0] < n.t + n.d - 0.01) accord(a, seconde(a[0] - n.t), seconde(a[1]), 0.6); });
    if (G.i === 0) S.taire(); G.i++; G.faute = G.aide = false; G.manque = ''; if (G.i >= G.P.length) { G.fini = true; montrer(); var moi = G; setTimeout(function () { if (G === moi && G.fini) fin(M.etoiles(G.bons, G.P.length)); }, 900 / PRESSE); } else montrer();
  }
  function rate(t) { G.faute = true; if (!G.N.lumiere && !G.aide) { G.aide = true; dit(t, '', G.dejaDit); G.dejaDit = true; montrer(); } }
  function jouerNote(m) {
    var b = $('.lame[data-m="' + m + '"]'); if (!G || G.auto) return; S.lame(m); eclat(b, 'tape'); maillet(b, G.N.mains && G.P[G.i] ? G.P[G.i].main : 'd');
    if (G.marche) { viser(function (n) { return n.m === m; }, 'm'); return; } if (G.fini || G.N.tempo) return;
    if (G.P[G.i].m === m) reussi(); else rate('Ça, c’est ' + M.dire(m) + '. Cherche ' + M.dire(G.P[G.i].m) + ' : regarde, elle brille.');
  }
  function frapper(p) {
    if (!G || G.auto) return; S.piece(p); eclat($('.piece[data-p="' + p + '"]'), 'tape'); eclat($('.kit [data-p="' + p + '"]:not(button)'), 'saute');
    if (G.marche) { viser(function (n) { return n.p.indexOf(p) >= 0 && (n.fait || '').indexOf(p) < 0; }, p); return; } if (G.fini || G.N.tempo) return;
    if (G.manque.indexOf(p) < 0) { G.faute = true; return; } G.manque = G.manque.replace(p, ''); if (G.manque) { montrer(); return; }
    var n = G.P[G.i]; G.c.notes.forEach(function (x) { if (x[0] >= n.t - 0.01 && x[0] < n.t + n.d - 0.01) S.chant(x[2], seconde(x[0] - n.t), seconde(x[1])); }); G.c.accords.forEach(function (a) { if (a[0] >= n.t - 0.01 && a[0] < n.t + n.d - 0.01) accord(a, seconde(a[0] - n.t), seconde(a[1]), 0.8); }); reussi();
  }
  /* la flûte : on bouche, on débouche, puis on souffle */
  function trous(but) {
    var pret = !!but && but === G.trous; tous('.trou').forEach(function (b, i) { var o = G.trous[i] === '1'; b.setAttribute('aria-pressed', o); b.classList.toggle('brille', !!but && but[i] === '1' && !o); b.classList.toggle('leve', !!but && but[i] === '0' && o); });
    $('#souffle').classList.toggle('brille', pret); if (but && !G.auto) { var n = G.P[G.i]; $('#entendu').textContent = ''; dernier = pret ? 'Souffle : ' + M.dire(n.m) + ' !' : M.dire(n.m) + ' : ' + M.direTrous(but) + '.'; $('#bulle').textContent = insec(dernier); }      // pas dit à chaque note : le bouton « Réécouter » le dit
  }
  function boucher(i) { if (!G || G.auto) return; G.trous = G.trous.split('').map(function (x, k) { return k === i ? (x === '1' ? '0' : '1') : x; }).join(''); montrer(); }
  function souffler() {
    if (!G || G.auto) return; var m = M.entendre(G.trous, J.allemande), n = G.P[G.i]; eclat($('#souffle'), 'tape'); eclat($('.flute'), 'sonne');
    if (!m) { S.air(); $('#entendu').textContent = 'pfff…'; if (!G.fini) rate('Ces trous ne font pas une note. Regarde les trous qui brillent.'); return; }
    S.silence(); S.flute(m, 0, n ? Math.max(0.4, seconde(n.d)) : 0.6); if (G.fini) return; if (n.m === m) { reussi(); $('#entendu').textContent = M.dire(m) + ' !'; } else { $('#entendu').textContent = M.dire(m); rate('Ça, c’est ' + M.dire(m) + '. Pour ' + M.dire(n.m) + ', regarde les trous qui brillent.'); }
  }

  /* ---------- la chanson avance toute seule : en rythme, ou « Écouter » ---------- */
  function arreter() { if (!G) return; clearInterval(G.min); cancelAnimationFrame(G.raf); G.marche = G.auto = false; boutonEcouter(); }
  function defiler(auto) {
    arreter(); recommencer(); S.silence(); $('#partir').hidden = true; G.marche = true; G.auto = auto; G.strays = 0; boutonEcouter(); montrer(true); if (!auto) dit('Écoute les petits coups, puis joue avec la musique !', 'chante', true);
    var bpm = G.c.tempo * (auto ? (G.N.tempo ? G.N.tempo : 0.75) : G.N.tempo) * PRESSE, mes = M.mesure(G.c), pas = 60 / bpm, avant = auto ? 1 : Math.max(3, mes), t0 = performance.now() / 1000 + avant * pas, file = [], moi = G, k = 0, fin1 = G.P[G.P.length - 1], bout = fin1.t + fin1.d, b = G.ins === 'batterie';
    moi.pas = pas; moi.t0 = t0; moi.reste = 0;
    function mettre(t, f) { file.push([t, f]); }
    if (!auto) for (var i = 0; i < avant; i++) (function (i) { mettre(i - avant, function (d) { S.tic(d, i === 0); }); })(i);
    if (b) G.c.notes.forEach(function (n) { if (n[0] < bout) mettre(n[0], function (d) { S.chant(n[2], d, n[1] * pas); }); });
    G.c.accords.forEach(function (a) { if (a[0] < bout) mettre(a[0], function (d) { accord(a, d, a[1] * pas, 0.9); }); });
    if (auto) G.P.forEach(function (n, i) { mettre(n.t, function (d) { if (b) n.p.split('').forEach(function (p) { S.piece(p, d); }); else if (G.ins === 'xylo') S.lame(n.m, d); else S.flute(n.m, d, n.d * pas * 0.92); setTimeout(function () { if (G === moi && moi.auto && moi.t0 === t0) voirJouer(n, i); }, d * 1000); }); });
    file.sort(function (a, b) { return a[0] - b[0]; });
    function semer() { var ici = performance.now() / 1000; while (k < file.length && t0 + file[k][0] * pas < ici + 0.13) { file[k][1](Math.max(0, t0 + file[k][0] * pas - ici)); k++; } }
    moi.min = setInterval(semer, 30); semer();
    (function image() {
      if (G !== moi || !moi.marche || moi.t0 !== t0) return; var t = (performance.now() / 1000 - t0) / pas, i = 0; while (i < G.P.length - 1 && G.P[i + 1].t <= t) i++;
      var a = G.P[i], x = t < G.P[0].t ? G.x[0] + (t - G.P[0].t) * 48 : G.x[i] + ((i < G.x.length - 1 ? G.x[i + 1] : G.large) - G.x[i]) * Math.min(1, (t - a.t) / a.d); glisser(x, true);
      if (!auto) { G.P.forEach(function (n, j) { if (!n.passe && (t - n.t) * pas > M.JUSTE) { n.passe = true; if (!G.el[j].classList.contains('bon')) G.el[j].classList.add('manque'); } }); eclairer(t); }
      if (t > bout + 0.4) { arreter(); if (auto) { recommencer(); dit(G.N.tempo ? 'À toi ! Touche : c’est parti !' : 'À toi !', 'chante'); } else { var tot = G.P.reduce(function (s, n) { return s + (n.p ? n.p.length : 1); }, 0); fin(M.etoiles(G.bons - G.strays * 0.5, tot)); } return; }
      moi.raf = requestAnimationFrame(image);
    })();
    G.P.forEach(function (n) { n.passe = false; n.fait = ''; });
  }
  function eclairer(t) {      // en rythme, l'instrument s'éclaire juste avant
    var l = G.P.filter(function (n) { return !n.passe && (n.fait || '').length < (n.p ? n.p.length : 1) && n.t - t < 0.55 && n.t - t > -0.25; })[0], s = l ? (l.p || String(l.m)) : ''; if (s === G.lueur) return; G.lueur = s;
    tous('.lame').forEach(function (b) { b.classList.toggle('brille', b.dataset.m === s); }); tous('.piece').forEach(function (b) { b.classList.toggle('brille', s.indexOf(b.dataset.p) >= 0); });
  }
  function viser(bon, quoi) {
    var t = performance.now() / 1000, mieux = null; G.P.forEach(function (n, i) { if (!bon(n) || quoi === 'm' && n.fait) return; var e = Math.abs(t - G.t0 - n.t * G.pas); if (e <= M.JUSTE && (!mieux || e < mieux.e)) mieux = { n: n, i: i, e: e }; });
    if (!mieux) { if (t > G.t0 - M.JUSTE) G.strays++; return; } mieux.n.fait = (mieux.n.fait || '') + quoi; G.bons++; if (mieux.n.fait.length >= (mieux.n.p ? mieux.n.p.length : 1)) G.el[mieux.i].classList.add('bon');
  }
  function voirJouer(n, i) {
    G.el.forEach(function (e, j) { e.classList.toggle('ici', j === i); if (j < i) e.classList.add('bon'); });
    if (G.ins === 'xylo') { var b = $('.lame[data-m="' + n.m + '"]'); eclat(b, 'tape'); maillet(b, n.main); } if (G.ins === 'batterie') n.p.split('').forEach(function (p) { eclat($('.piece[data-p="' + p + '"]'), 'tape'); eclat($('.kit [data-p="' + p + '"]:not(button)'), 'saute'); });
    if (G.ins === 'flute') { G.trous = M.trous(n.m, J.allemande); trous(''); eclat($('.flute'), 'sonne'); $('#entendu').textContent = M.dire(n.m); }
  }
  S.auDepart = function () { if (G && G.marche) { arreter(); recommencer(); } };

  /* ---------- la fin d'une chanson ---------- */
  var VRAI = { xylo: 'En vrai : écoute cette chanson dans ta tête, et tape son rythme sur la table, du bout des doigts.', batterie: 'En vrai : un coussin, une boîte et deux cuillères en bois font une belle batterie.', flute: 'En vrai : souffle tout doucement, comme pour faire bouger une plume.' };
  function fin(n) {
    var k = cle(G.ins, G.c, G.k), avant = etoiles[k] || 0, l = M.chansons(G.ins, C), suite = l[(l.indexOf(G.c) + 1) % l.length], N = M.instrument(G.ins).niveaux, t = ['Tu es allé au bout !', 'Bien joué !', 'Magnifique !'][n - 1] + ' ' + ['Une étoile', 'Deux étoiles', 'Trois étoiles'][n - 1] + '. ' + VRAI[G.ins];
    G.fini = true; if (n > avant) { etoiles[k] = n; ecrire(CLE, { etoiles: etoiles }); } S.fete();
    ouvrir('<div class="bravo"><div class="oiseau" aria-hidden="true">' + D.mimi('bravo') + '</div><div class="ets">' + [1, 2, 3].map(function (i) { return D.etoile(i <= n); }).join('') + '</div><p>' + insec(t) + '</p><div class="rang-b"><button type="button" class="gros" id="b-encore">' + D.signe('encore') + 'Encore</button>' + (G.k + 1 < N.length ? '<button type="button" class="gros un" id="b-niveau"><span class="rang">' + (G.k + 2) + '</span>' + N[G.k + 1].nom + '</button>' : '') + '<button type="button" class="gros" id="b-suite"><span aria-hidden="true">' + suite.dessin + '</span>Autre chanson</button></div></div>', 'Bravo', true);
    dernier = t; S.dire(t); $('#b-encore').onclick = function () { entrer(G.ins, G.c.id, G.k); }; $('#b-suite').onclick = function () { entrer(G.ins, suite.id, G.k); }; if ($('#b-niveau')) $('#b-niveau').onclick = function () { entrer(G.ins, G.c.id, G.k + 1); };
  }

  /* ---------- les feuilles : chansons et niveaux ---------- */
  var retour = null, lu = '', REDIRE = '<button type="button" class="rond redire" aria-label="Réécouter">' + $('#redire').innerHTML + '</button>';
  function ouvrir(html, titre, seule) { retour = document.activeElement; feuille.className = seule ? 'seule' : ''; feuille.setAttribute('aria-label', titre); feuille.innerHTML = '<div class="carton">' + (seule ? '<div class="coin">' + REDIRE + '</div>' : '<div class="haut"><h2>' + titre + '</h2>' + REDIRE + '<button type="button" class="rond" id="fermer" aria-label="Fermer"><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M6 6l12 12M18 6L6 18"/></svg></button></div>') + html + '</div>'; feuille.hidden = false; $('#feuille .redire').onclick = function () { S.dire(seule ? dernier : lu); }; if (!seule) $('#fermer').onclick = fermer; var b = feuille.querySelector(seule ? '.gros' : '#fermer'); if (b) b.focus({ preventScroll: true }); }
  function fermer() { if (feuille.hidden) return; feuille.hidden = true; feuille.innerHTML = ''; if (retour && retour.isConnected) retour.focus({ preventScroll: true }); if (G && G.fini) recommencer(); }
  feuille.addEventListener('click', function (e) { if (e.target === feuille && !feuille.classList.contains('seule')) fermer(); });
  function pause() { if (G.marche) { arreter(); S.silence(); recommencer(); } }
  $('#chanson').onclick = function () {
    pause(); ouvrir((G.ins === 'batterie' ? '' : '<div class="langues" role="group" aria-label="Langue des paroles">' + Object.keys(LANGUES).map(function (l) { return '<button type="button" data-l="' + l + '" lang="' + l + '" aria-pressed="' + (l === langue()) + '">' + LANGUES[l] + '</button>'; }).join('') + '</div>') + '<div class="liste">' + M.chansons(G.ins, C).map(function (c) { var n = etoiles[cle(G.ins, c, G.k)] || 0; return '<button type="button" class="titre' + (c === G.c ? ' ici' : '') + '" data-c="' + c.id + '"><span aria-hidden="true">' + c.dessin + '</span><b lang="' + c.origine + '">' + esc(c.titre) + '</b><i>' + [1, 2, 3].map(function (i) { return D.etoile(i <= n); }).join('') + '</i></button>'; }).join('') + '</div>', 'Choisis ta chanson');
    lu = 'Choisis ta chanson. Tu jouais : ' + G.c.titre + '.'; S.dire('Choisis ta chanson.'); tous('[data-c]', feuille).forEach(function (b) { b.onclick = function () { entrer(G.ins, b.dataset.c, G.k); }; });
    tous('[data-l]', feuille).forEach(function (b) { b.onclick = function () { J.langue = b.dataset.l; garder(); tous('[data-l]', feuille).forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); ruban(); recommencer(); }; });
  };
  $('#niveau').onclick = function () {
    pause(); ouvrir('<div class="niveaux">' + M.instrument(G.ins).niveaux.map(function (N, k) { var n = etoiles[cle(G.ins, G.c, k)] || 0; return '<button type="button" class="niv' + (k === G.k ? ' ici' : '') + '" data-k="' + k + '"><span class="rang">' + (k + 1) + '</span><b>' + N.nom + '</b><i>' + [1, 2, 3].map(function (i) { return D.etoile(i <= n); }).join('') + '</i></button>'; }).join('') + '</div>' + (G.ins === 'flute' ? '<h3>Ta vraie flûte</h3><div class="sorte" role="group" aria-label="Ta vraie flûte"><button type="button" data-s="0" aria-pressed="' + !J.allemande + '"><b>Baroque</b><small>souvent un B, derrière</small></button><button type="button" data-s="1" aria-pressed="' + J.allemande + '"><b>Allemande</b><small>souvent un G, derrière</small></button></div><p class="petit">Seul le fa change, dans ces chansons.</p>' : ''), 'Choisis ton niveau');
    lu = 'Choisis ton niveau. ' + M.instrument(G.ins).niveaux.map(function (N, k) { return (k + 1) + ' : ' + N.nom + '. '; }).join('') + (G.ins === 'flute' ? 'Ta vraie flûte : baroque, souvent un B, derrière. Allemande, souvent un G, derrière. Seul le fa change, dans ces chansons.' : ''); S.dire('Choisis ton niveau.'); tous('[data-k]', feuille).forEach(function (b) { b.onclick = function () { entrer(G.ins, G.c.id, +b.dataset.k); }; });
    tous('[data-s]', feuille).forEach(function (b) { b.onclick = function () { J.allemande = b.dataset.s === '1'; garder(); tous('[data-s]', feuille).forEach(function (x) { x.setAttribute('aria-pressed', x === b); }); montrer(true); }; });
  };
  accueil();
  window.Instruments = { etat: function () { return G ? { ins: G.ins, chanson: G.c.id, k: G.k, i: G.i, n: G.P.length, attendu: G.P[G.i] || null, trous: G.trous, marche: !!G.marche, auto: !!G.auto, fini: !!G.fini, bons: G.bons, t0: G.t0, pas: G.pas, P: G.P, etoiles: etoiles } : { ins: '', etoiles: etoiles }; }, entrer: entrer };
})();
