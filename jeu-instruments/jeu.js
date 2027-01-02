/* Le kiosque des instruments : les écrans et le jeu. La théorie est dans musique.js, les chansons dans chansons.js (tirées de partitions/).
 * Gardé sur l'appareil :
 *   instruments-v1          { etoiles: { 'xylo-frere_jacques-n1': 3 } } : ce qui est réussi (joueurs.js en fait des points)
 *   instruments-v1-journal  les réglages : son, langue des paroles, sorte de flûte, dernière chanson et dernier niveau de chaque instrument ; cordes : le carnet de cordes.js, gardé tel quel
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
  var etoiles = {}, J = (function (l) { return { muet: !!l.muet, langue: LANGUES[l.langue] ? l.langue : '', allemande: !!l.allemande, ou: objet(l.ou), cordes: objet(l.cordes) }; })(lire(JOURNAL));
  (function (e) { Object.keys(e).forEach(function (k) { if (e[k] === 1 || e[k] === 2 || e[k] === 3) etoiles[k] = e[k]; }); })(objet(lire(CLE).etoiles));
  function garder() { ecrire(JOURNAL, J); }
  function cle(ins, c, k) { return ins + '-' + c.id + '-n' + (k + 1); }
  function total(ins) { return Object.keys(etoiles).reduce(function (n, k) { return n + (k.indexOf(ins + '-') === 0 ? etoiles[k] : 0); }, 0); }
  function trouver(ins, id) { var l = M.chansons(ins, C); return l.filter(function (c) { return c.id === id; })[0] || l.filter(function (c) { return c.id === 'au_clair_de_la_lune'; })[0] || l[0]; }
  S.muet = J.muet;
  document.body.insertAdjacentHTML('afterbegin', D.defs() + window.CordesDessins.defs()); $('#decor').innerHTML = D.decor();

  /* ---------- Mimi parle : la bulle et la voix disent la même chose ---------- */
  var dernier = '';
  function dit(t, humeur, silencieux) { dernier = t; var b = $('#bulle'), m = $('#mimi'); if (b) b.textContent = insec(t); if (m) m.innerHTML = D.mimi(humeur || ''); if (!silencieux) S.dire(t); }
  $('#redire').onclick = function () { S.dire(dernier); };
  function sonBouton() { $('#son').setAttribute('aria-pressed', J.muet); $('#son').setAttribute('aria-label', J.muet ? 'Remettre le son' : 'Couper le son'); } sonBouton();
  $('#son').onclick = function () { J.muet = S.muet = !J.muet; if (J.muet) { S.taire(); S.silence(); } else S.ouvrir(); garder(); sonBouton(); };
  // un instrument répond quand le doigt se pose, pas quand il se lève ; plusieurs doigts à la fois sont permis
  function poser(b, f) { var t = -1e9; b.addEventListener('pointerdown', function (e) { if (e.button) return; t = performance.now(); f(e); }); b.addEventListener('click', function (e) { if (performance.now() - t > 700) f(e); t = -1e9; }); }

  /* ---------- l'accueil : huit instruments, un toucher et l'on joue ---------- */
  var G = null;      // la partie en cours
  function accueil() {
    arreter(); G = null; S.silence(); fermer(); document.body.className = 'e-accueil'; $('#maison').hidden = $('#choix').hidden = true; $('#retour').hidden = false;
    page.innerHTML = '<div class="tete"><div id="mimi" aria-hidden="true"></div><div><h1>Le kiosque des instruments</h1><p id="bulle"></p></div></div><div class="trois">' + M.INSTRUMENTS.map(function (i) { var n = total(i.id); return '<button type="button" class="ins" data-i="' + i.id + '"><span class="im">' + D.vignette(i.id) + '</span><b>' + i.nom + '</b><span class="nb">' + D.etoile(n > 0) + (n || 'Joue !') + '</span></button>'; }).join('') + '<a class="ins monde" href="cordes.html"><span class="im">' + D.vignette('monde') + '</span><b>Les cordes du monde</b><span class="nb">' + D.etoile(total('cordes') > 0) + (total('cordes') || 'Douze instruments') + '</span></a></div><p class="note">39 chansons du monde. Les sons sont fabriqués par l’ordinateur&nbsp;: en vrai, c’est encore plus beau.</p><p data-creuser></p>'; if (window.Creuser) window.Creuser.entree();
    tous('.ins').forEach(function (b) { b.onclick = function () { S.ouvrir(); entrer(b.dataset.i); }; }); dit('Choisis un instrument, et joue une chanson !', 'chante');
  }
  $('#maison').onclick = accueil;

  /* ---------- entrer dans un instrument : on peut jouer aussitôt ---------- */
  function entrer(ins, id, k) {
    var ou = objet(J.ou[ins]), N = M.instrument(ins).niveaux, c = trouver(ins, id || ou.c); if (k === undefined) k = ou.k >= 0 && ou.k < N.length ? Math.floor(ou.k) : 0;
    J.ou[ins] = { c: c.id, k: k }; garder(); fermer(); arreter(); S.silence();
    G = { ins: ins, c: c, k: k, N: N[k], P: M.partie(ins, c, k), ton: N[k].jeu ? M.tonAccords(ins, c) : ins === 'flute' && N[k].long === 'debut' ? M.decalage(c) : M.CORDES[ins] && M.CORDES[ins].voix ? M.ton(ins, c, N[k].long === 'debut') : 0, trous: '00000000', corde: M.CORDES[ins], pose: [] }; dresser(); recommencer(); dit((c.origine === 'fr' ? c.titre + '. ' : '') + G.N.dit + (G.N.tempo ? ' Touche : c’est parti !' : ''));
  }
  function dresser() {
    document.body.className = 'e-jeu i-' + G.ins + (G.N.lire === 'portee' ? ' portee' : '') + (G.corde ? ' i-corde' : '') + (G.N.tempo ? ' tempo' : ''); $('#maison').hidden = $('#choix').hidden = false; $('#retour').hidden = true;
    $('#chanson').innerHTML = '<span class="emo" aria-hidden="true">' + G.c.dessin + '</span><b>' + esc(G.c.titre) + '</b><i aria-hidden="true">▾</i>'; $('#chanson').setAttribute('aria-label', 'Chanson : ' + G.c.titre + '. Changer');
    $('#niveau').innerHTML = '<span class="rang">' + (G.k + 1) + '</span><b>' + G.N.nom + '</b><i aria-hidden="true">▾</i>'; $('#niveau').setAttribute('aria-label', 'Niveau ' + (G.k + 1) + ', ' + G.N.nom + '. Changer');
    page.innerHTML = '<div id="ruban" aria-hidden="true"><div class="trait"></div>' + (G.N.lire === 'portee' ? D.cle() : G.N.lire === 'tablature' ? '<div id="noms">' + G.corde.noms.map(function (n, i) { return '<b style="--r:' + (G.corde.noms.length - 1 - i) + '">' + n + '</b>'; }).join('') + '</div>' : '') + '<div id="bande"></div></div><div id="scene"><div id="cote"><div id="mimi" aria-hidden="true"></div><p id="bulle"></p></div>' + ({ xylo: xylo, batterie: batterie, flute: flute, ukulele: cordes, guitare: cordes, violon: cordes, erhu: cordes, guzheng: guzheng })[G.ins]() + '</div><button type="button" id="partir" hidden>' + D.signe('joue') + 'C’est parti !</button>';
    boutonEcouter(); ruban(); brancher(); $('#partir').onclick = function () { S.ouvrir(); S.taire(); defiler(false); };
  }
  function boutonEcouter() { var b = $('#demo'), en = !!(G && G.auto); b.innerHTML = D.signe(en ? 'stop' : 'note') + '<b>' + (en ? 'Arrêter' : 'Montre-moi') + '</b>'; b.setAttribute('aria-label', en ? 'Arrêter la chanson' : 'Montre-moi la chanson'); }
  $('#demo').onclick = function () { if (!G) return; S.ouvrir(); S.taire(); if (G.auto) { arreter(); S.silence(); recommencer(); return; } arreter(); S.silence(); recommencer(); if (G.ins === 'flute') dit('Écoute, et regarde les doigts. Tu as une vraie flûte ? Joue en même temps !', 'chante', true); if (G.corde) dit('Écoute, et regarde les doigts sur le manche.', 'chante', true); defiler(true); };

  /* ---------- le ruban : ce qui vient ---------- */
  function langue() { var l = window.Joueurs && Joueurs.langue ? Joueurs.langue() : 'fr'; return J.langue || (l !== 'fr' && LANGUES[l] ? l : LANGUES[G.c.origine] ? G.c.origine : 'fr'); }      // un enfant qui joue en anglais lit d'abord les paroles en anglais
  function ruban() {
    var x = 0, h = '', syl = G.c.paroles[langue()].split(' '), p = G.N.lire === 'portee', b = G.ins === 'batterie', signe = p ? M.signes(G.P) : []; G.x = [];
    $('#ruban').className = b ? 'coups' : p ? 'lignes' : G.N.jeu ? 'grille' : G.N.lire === 'tablature' ? 'tab t' + G.corde.vide.length : ''; if (G.N.jeu) { grille(); return; }
    G.P.forEach(function (n, i) {
      var s = b ? '' : M.syllabe(syl[n.i] || '_'), a = b ? null : M.fiche(n.m), large = Math.max(b ? 40 : 44, n.d * 42, s.length * (langue() === 'zh' ? 20 : 9) + 12); G.x.push(x + large / 2);
      if (b) h += '<div class="n" style="left:' + x + 'px;width:' + large + 'px">' + n.p.split('').map(function (q) { return '<i class="p-' + q + '"></i>'; }).join('') + '</div>';
      else if (p) h += '<div class="n" style="left:' + x + 'px;width:' + large + 'px">' + D.noteEcrite(M.degre(n.m), n.d, signe[i]) + '<span lang="' + langue() + '">' + esc(s) + '</span></div>';
      else if (G.N.lire === 'tablature') h += '<div class="n" style="left:' + x + 'px;width:' + large + 'px"><i style="--r:' + (G.corde.vide.length - 1 - n.c) + '">' + n.f + '</i><span lang="' + langue() + '">' + esc(s) + '</span></div>';
      else h += '<div class="n" style="left:' + x + 'px;width:' + large + 'px"><i style="--c:' + a.c + '">' + a.nom + (a.haut ? '<sup>+</sup>' : '') + '</i><span lang="' + langue() + '">' + esc(s) + '</span></div>';
      x += large;
    });
    G.large = x; $('#bande').innerHTML = h; G.el = tous('#bande .n');
  }
  function grille() {      // les accords et, dessous, ce qu'on chante pendant ce temps
    var x = 0, h = ''; G.P.forEach(function (n) {
      var t = M.mots(G.c, langue(), n), large = Math.max(n.change ? 72 : 48, n.d * 26, t.length * (langue() === 'zh' ? 19 : 9.4) + 16); G.x.push(x + large / 2);
      h += '<div class="n" style="left:' + x + 'px;width:' + large + 'px">' + (n.change ? '<i style="--c:' + M.couleur(n.a.base) + '">' + n.a.court + '<small>' + n.a.cle + '</small></i>' : '<i class="coup" style="--c:' + M.couleur(n.a.base) + '">↓</i>') + '<span lang="' + langue() + '">' + esc(t) + '</span></div>'; x += large;
    }); G.large = x; $('#bande').innerHTML = h; G.el = tous('#bande .n');
  }
  function glisser(x, vite) { var b = $('#bande'); if (!b) return; b.style.transition = vite || CALME ? 'none' : 'transform .22s ease-out'; b.style.transform = 'translateX(' + (-x).toFixed(1) + 'px)'; }

  /* ---------- les instruments ---------- */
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
  // le manche, vu comme sur un dessin d'accord : en haut les cordes à vide, puis les cases ; la caisse est dessous (ou à droite, sur un écran bas)
  // le guzheng, vu de la place du musicien puis redressé : la main gauche appuie en haut, la droite pince en bas ; entre les deux, les chevalets
  function guzheng() {
    var I = G.corde, n = I.vide.length, h = ''; [1, 0].forEach(function (f) { h += I.vide.map(function (v, c) { if (f && !I.appui[c]) return '<span class="rien"></span>'; var a = M.fiche(v + M.monte('guzheng', c, f)); return '<button type="button" class="case ' + (f ? 'appui' : 'pince') + '" data-c="' + c + '" data-f="' + f + '" style="--c:' + a.c + '" aria-label="Corde ' + (c + 1) + ', ' + (f ? 'appuyée, ' : '') + M.dire(a.m) + '"><i></i><b>' + a.nom + (a.haut ? '<sup>+</sup>' : '') + '</b></button>'; }).join(''); });
    return '<div class="cordes gz" style="--n:' + n + ';--f:1"><div class="manche">' + I.vide.map(function (v, c) { return '<span class="fil' + (c === 3 ? ' vert' : '') + '" data-c="' + c + '" style="--k:' + (c + 0.5) / n + ';--e:' + (4 - c * 0.35) + 'px"></span><span class="pont" style="--k:' + (c + 0.5) / n + ';--h:' + (44 - c * 1.6) + '%"></span>'; }).join('') + h + '</div></div>';
  }
  function cordes() {
    var I = G.corde, n = I.vide.length, h = '', f, fils = I.vide.map(function (v, c) { return '<span class="fil" data-c="' + c + '" style="--k:' + (c + 0.5) / n + ';--e:' + (n === 6 || I.archet ? 4.2 - c * 0.5 : [2.4, 3.4, 2.8, 2.2][c]) + 'px"></span>'; }).join('');
    for (f = 0; f <= I.cases; f++) h += I.vide.map(function (v, c) { return '<button type="button" class="case' + (f ? '' : ' nue') + '" data-c="' + c + '" data-f="' + f + '" style="--c:' + (I.voix ? M.fiche(v + M.monte(G.ins, c, f)).c : M.couleur(v + f)) + '" aria-label="Corde ' + (c + 1) + ', ' + I.noms[c] + ', ' + (f ? (I.voix ? 'doigt ' : 'case ') + f : 'à vide') + '">' + (f ? '' : '<b>' + I.noms[c] + '</b>') + '<i></i></button>'; }).join('');
    var c = I.archet ? '<span class="table"></span><span class="ouies"></span><span class="pied"></span>' + fils + '<span class="crin"></span>' : '<span class="table"></span><span class="rosace"></span>' + fils;
    return '<div class="cordes n' + n + (I.archet ? ' lisse c-' + G.ins : '') + '" style="--n:' + n + ';--f:' + I.cases + '"><div class="manche">' + fils + '' + h + '</div>' + (G.N.jeu ? '<button type="button" class="corps" id="gratte">' + c + '<b>' + D.signe('main') + 'Gratte</b><em id="entendu"></em></button>' : '<div class="corps" aria-hidden="true">' + c + '</div>') + '</div>';
  }
  var tourne = 0; window.addEventListener('resize', function () { clearTimeout(tourne); tourne = setTimeout(function () { var f = $('.flute'); if (G && f && f.classList.contains('couchee') !== couche()) { var t = dernier, i = G.i, tr = G.trous; if (G.marche) { arreter(); recommencer(); i = 0; } dresser(); G.trous = tr; G.i = i; dit(t, '', true); montrer(true); } }, 150); });
  function brancher() {
    tous('.lame').forEach(function (b) { poser(b, function () { jouerNote(+b.dataset.m); }); }); tous('.piece').forEach(function (b) { poser(b, function () { frapper(b.dataset.p); }); });
    tous('.trou').forEach(function (b) { poser(b, function () { boucher(+b.dataset.t); }); }); if ($('#souffle')) poser($('#souffle'), souffler);
    tous('.case').forEach(function (b) { poser(b, function () { appuyer(+b.dataset.c, +b.dataset.f); }); }); if ($('#gratte')) poser($('#gratte'), gratter);
  }
  document.addEventListener('keydown', function (e) {
    if (e.key === 'Escape' && !feuille.hidden) { fermer(); return; } if (!G || !feuille.hidden || e.repeat || e.ctrlKey || e.metaKey || e.altKey) return; var k = e.key.toLowerCase(), n = /^\d$/.test(k) ? +k : -1;
    if (G.ins === 'xylo' && n >= 1 && n <= 8) jouerNote(M.NOTES[n - 1].m); if (G.ins === 'flute' && n >= 0 && n <= 7) boucher(n); if (G.ins === 'flute' && k === 's') souffler(); if (G.N.jeu && k === 'g') gratter();
    if (G.corde && G.corde.voix) { var r = -1, f = -1; [/^Digit([1-9])$/, /^Key([QWERT])$/, /^Key([ASDFG])$/, /^Key([ZXCVB])$/].forEach(function (x, i) { var q = x.exec(e.code); if (q) { r = i; f = i ? ['QWERT', 'ASDFG', 'ZXCVB'][i - 1].indexOf(q[1]) : q[1] - 1; } }); var b = r < 0 ? null : $(G.corde.appui ? '.case[data-c="' + f + '"][data-f="' + r + '"]' : '.case[data-c="' + r + '"][data-f="' + f + '"]'); if (b) appuyer(+b.dataset.c, +b.dataset.f); }      // une rangée du clavier par corde, une touche par doigt ; au guzheng, la rangée d'en haut pince, celle du dessous appuie
    if (G.ins === 'batterie') { var p = { f: 'g', j: 'c', k: 'h', t: 't', y: 'y' }[k]; if (p) frapper(p); }
  });
  function eclat(b, cl) { if (!b) return; b.classList.remove(cl); void b.offsetWidth; b.classList.add(cl); }
  function maillet(b, main) { var m = $('#maillet'); if (!m || !b) return; m.className = main === 'g' ? 'g' : 'd'; m.style.left = b.offsetLeft + b.offsetWidth / 2 + 'px'; m.style.top = b.offsetTop + b.offsetHeight * 0.52 + 'px'; eclat(m, 'tape'); }

  /* ---------- la chanson attend l'enfant ---------- */
  function recommencer() { if (!G) return; G.i = 0; G.bons = 0; G.faute = false; G.aide = false; G.manque = ''; G.fini = false; G.el.forEach(function (e) { e.className = 'n'; }); if (G.ins === 'flute') { G.trous = '00000000'; } G.pose = G.corde ? G.corde.vide.map(function () { return 0; }) : []; $('#partir').hidden = !G.N.tempo; montrer(true); }
  function accord(a, d, duree, v) { S.accord((a[2] + G.ton + 24) % 12, a[3].map(function (x) { return (x + G.ton + 24) % 12; }), d, duree, v); }
  function seconde(n) { return n * 60 / G.c.tempo; }
  function montrer(vite) {      // la note à jouer : sur le ruban, et sur l'instrument si le niveau l'éclaire
    var n = G.P[G.i], lit = n && !G.marche && !G.N.tempo && (G.N.lumiere || G.aide); if (!G.marche) glisser(n ? G.x[G.i] : G.large, vite);
    G.el.forEach(function (e, i) { e.classList.toggle('ici', i === G.i && !G.marche); });
    if (G.ins === 'xylo') { tous('.lame').forEach(function (b) { b.classList.toggle('brille', !!lit && +b.dataset.m === n.m); }); if (lit && G.N.mains) { var b = $('.lame.brille'), m = $('#maillet'); m.className = n.main + ' pret'; m.style.left = b.offsetLeft + b.offsetWidth / 2 + 'px'; m.style.top = b.offsetTop + b.offsetHeight * 0.52 + 'px'; } }
    if (G.ins === 'batterie') { if (n && !G.manque) G.manque = n.p; tous('.piece').forEach(function (b) { b.classList.toggle('brille', !!lit && G.manque.indexOf(b.dataset.p) >= 0); }); }
    if (G.corde) manche(n, !!lit);
    if (G.ins === 'flute') trous(lit ? M.trous(n.m, J.allemande) : '');
  }
  function reussi() {      // la bonne note : elle s'éteint, la suivante s'éclaire
    var n = G.P[G.i], e = G.el[G.i]; e.classList.add(G.faute ? 'aide' : 'bon'); if (!G.faute) G.bons++; if (G.ins !== 'batterie' && !G.N.jeu) G.c.accords.forEach(function (a) { if (a[0] >= n.t - 0.01 && a[0] < n.t + n.d - 0.01) accord(a, seconde(a[0] - n.t), seconde(a[1]), G.corde ? 0.35 : 0.6); });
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
  /* les cordes : une case touchée sonne ; pour un accord, les doigts restent posés, puis on gratte */
  function manche(n, lit) {
    var a = G.N.jeu && n ? G.G || n.a : null, libre = G.N.jeu === 'gratte', pret = !!a && !libre && bonnePose(a); if (a && libre) G.pose = a.cases.map(function (f) { return Math.max(0, f); });
    tous('.case').forEach(function (b) {
      var c = +b.dataset.c, f = +b.dataset.f, i = b.querySelector('i'), t = '', brille = false, pose = false, leve = false, muette = false;
      if (a) { pose = f > 0 && G.pose[c] === f; brille = lit && !libre && f > 0 && a.cases[c] === f && !pose; leve = lit && pose && a.cases[c] !== f; muette = !f && a.cases[c] < 0 && (lit || libre); t = muette ? '✕' : (brille || pose) && a.cases[c] === f ? a.doigts[c] : ''; if (f) b.setAttribute('aria-pressed', pose); }
      else if (n && !G.N.jeu) { brille = lit && c === n.c && f === n.f; t = brille && f ? (G.corde.appui ? '↓' : f) : ''; }
      i.textContent = t; b.classList.toggle('brille', brille); b.classList.toggle('pose', pose); b.classList.toggle('leve', leve); b.classList.toggle('muette', muette); b.style.setProperty('--d', a && a.doigts[c] ? ['', '#3d6bd6', '#2f9e58', '#d5630f', '#8a4cc8'][a.doigts[c]] : '#5d5470');
    });
    if ($('#gratte')) $('#gratte').classList.toggle('brille', pret && lit);
    if (a && lit && !G.auto && !G.fini) { dernier = pret ? 'Gratte : ' + a.nom + ' !' : a.nom + ' : ' + direDoigts(a) + '.'; if (G.i || G.pose.some(Boolean)) $('#bulle').textContent = insec(dernier); }
  }
  function direDoigts(a) { var l = a.cases.map(function (f, c) { return a.doigts[c] ? [a.doigts[c], M.QUATRE[a.doigts[c]] + ' en case ' + f + ' sur la corde de ' + G.corde.noms[c] + (G.corde.noms.length === 6 && (c === 0 || c === 5) ? c ? ' aigu' : ' grave' : '')] : null; }).filter(Boolean); return l.sort(function (x, y) { return x[0] - y[0]; }).map(function (x) { return x[1]; }).join(', '); }
  function bonnePose(a) { return a.cases.every(function (f, c) { return Math.max(0, f) === G.pose[c]; }); }
  function sonner(a) { return G.corde.vide.map(function (v, c) { return a.cases[c] < 0 ? 0 : v + G.pose[c]; }); }
  function vibrer(c) { tous('.fil[data-c="' + c + '"]').forEach(function (x) { eclat(x, 'vibre'); }); }
  function appuyer(c, f) {
    if (!G || G.auto || G.N.jeu === 'gratte') return; var k = M.monte(G.ins, c, f), m = G.corde.vide[c] + k, n = G.P[G.i]; vibrer(c); if (G.marche) n = viser(function (x) { return x.m === m; }, 'm') || n;
    if (G.N.jeu) { if (G.fini) return; G.pose[c] = G.pose[c] === f ? 0 : f; S.corde(G.ins, c, G.corde.vide[c] + G.pose[c], 0, 0.45); montrer(); return; }
    S.corde(G.ins, c, m, 0, 1, { duree: !n ? 0.6 : G.marche ? n.d * G.pas * 0.94 : seconde(n.d), monte: G.corde.appui && k }); if (G.corde.archet) eclat($('.crin'), 'tire'); eclat($('.case[data-c="' + c + '"][data-f="' + f + '"]'), 'tape'); if (G.fini || G.marche || G.N.tempo) return;
    if (n.m === m) reussi(); else rate('Ça, c’est ' + M.nommer(m) + '. Cherche ' + M.dire(n.m) + ' : regarde ce qui brille.');
  }
  function gratter() {
    if (!G || G.auto) return; var n = G.P[G.i] || G.P[G.P.length - 1], a = G.marche && G.G || n.a, bon = bonnePose(a); S.gratter(G.ins, sonner(a)); eclat($('#gratte'), 'tape'); a.cases.forEach(function (f, c) { if (f >= 0) vibrer(c); });
    if (G.marche) { viser(function () { return true; }, 'm'); return; } if (G.fini || G.N.tempo) return;
    if (!bon) { G.faute = true; $('#entendu').textContent = ''; dit('Ce n’est pas encore ' + a.nom + '. ' + (G.pose.some(function (f, c) { return f && f !== a.cases[c]; }) ? 'Lève le doigt entouré de rouge, et pose ceux qui brillent.' : 'Pose les doigts qui brillent.'), '', G.dejaDit); G.dejaDit = true; return; }
    G.c.notes.forEach(function (x) { if (x[0] >= n.t - 0.01 && x[0] < n.t + n.d - 0.01) S.chant(x[2] + G.ton, seconde(x[0] - n.t) + 0.04, seconde(x[1])); }); $('#entendu').textContent = a.nom + ' !'; reussi();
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
  function arreter() { if (!G) return; clearInterval(G.min); cancelAnimationFrame(G.raf); G.marche = G.auto = false; G.G = null; boutonEcouter(); }
  function defiler(auto) {
    arreter(); recommencer(); S.silence(); $('#partir').hidden = true; G.marche = true; G.auto = auto; G.strays = 0; G.lueur = null; boutonEcouter(); montrer(true); if (!auto) dit('Écoute les petits coups, puis joue avec la musique !', 'chante', true);
    var bpm = G.c.tempo * (auto ? (G.N.tempo ? G.N.tempo : 0.75) : G.N.tempo) * PRESSE, mes = M.mesure(G.c), pas = 60 / bpm, avant = auto ? 1 : Math.max(3, mes), t0 = performance.now() / 1000 + avant * pas, file = [], moi = G, k = 0, fin1 = G.P[G.P.length - 1], bout = fin1.t + fin1.d, b = G.ins === 'batterie', j = !!G.N.jeu;
    moi.pas = pas; moi.t0 = t0; moi.reste = 0;
    function mettre(t, f) { file.push([t, f]); }
    if (!auto) for (var i = 0; i < avant; i++) (function (i) { mettre(i - avant, function (d) { S.tic(d, i === 0); }); })(i);
    if (b || j) G.c.notes.forEach(function (n) { if (n[0] < bout) mettre(n[0], function (d) { S.chant(n[2] + (j ? G.ton : 0), d, n[1] * pas); }); });
    if (!j) G.c.accords.forEach(function (a) { if (a[0] < bout) mettre(a[0], function (d) { accord(a, d, a[1] * pas, G.corde ? 0.4 : 0.9); }); });
    if (auto) G.P.forEach(function (n, i) { mettre(n.t, function (d) { if (b) n.p.split('').forEach(function (p) { S.piece(p, d); }); else if (G.ins === 'xylo') S.lame(n.m, d); else if (j) S.gratter(G.ins, G.corde.vide.map(function (v, c) { return n.a.cases[c] < 0 ? 0 : v + n.a.cases[c]; }), d); else if (G.corde) S.corde(G.ins, n.c, n.m, d, 1, { duree: n.d * pas * 0.94, monte: G.corde.appui && M.monte(G.ins, n.c, n.f) }); else S.flute(n.m, d, n.d * pas * 0.92); setTimeout(function () { if (G === moi && moi.auto && moi.t0 === t0) voirJouer(n, i); }, d * 1000); }); });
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
    if (G.N.jeu) { var p = G.P.filter(function (n) { return n.t - t < 0.45; }).pop() || G.P[0], u = G.P.some(function (n) { return !n.passe && !n.fait && Math.abs(n.t - t) < 0.25; }); if (p.a !== G.G) { G.G = p.a; manche(p, false); } $('#gratte').classList.toggle('brille', u); return; }
    var l = G.P.filter(function (n) { return !n.passe && (n.fait || '').length < (n.p ? n.p.length : 1) && n.t - t < 0.55 && n.t - t > -0.25; })[0], s = l ? (l.p || String(l.m)) : ''; if (s === G.lueur) return; G.lueur = s; if (G.corde) { manche(l || G.P[0], !!l); return; }
    tous('.lame').forEach(function (b) { b.classList.toggle('brille', b.dataset.m === s); }); tous('.piece').forEach(function (b) { b.classList.toggle('brille', s.indexOf(b.dataset.p) >= 0); });
  }
  function viser(bon, quoi) {
    var t = performance.now() / 1000, mieux = null; G.P.forEach(function (n, i) { if (!bon(n) || quoi === 'm' && n.fait) return; var e = Math.abs(t - G.t0 - n.t * G.pas); if (e <= M.JUSTE && (!mieux || e < mieux.e)) mieux = { n: n, i: i, e: e }; });
    if (!mieux) { if (t > G.t0 - M.JUSTE) G.strays++; return null; } mieux.n.fait = (mieux.n.fait || '') + quoi; G.bons++; if (mieux.n.fait.length >= (mieux.n.p ? mieux.n.p.length : 1)) G.el[mieux.i].classList.add('bon'); return mieux.n;
  }
  function voirJouer(n, i) {
    G.el.forEach(function (e, j) { e.classList.toggle('ici', j === i); if (j < i) e.classList.add('bon'); });
    if (G.ins === 'xylo') { var b = $('.lame[data-m="' + n.m + '"]'); eclat(b, 'tape'); maillet(b, n.main); } if (G.ins === 'batterie') n.p.split('').forEach(function (p) { eclat($('.piece[data-p="' + p + '"]'), 'tape'); eclat($('.kit [data-p="' + p + '"]:not(button)'), 'saute'); });
    if (G.N.jeu) { G.G = n.a; G.pose = n.a.cases.map(function (f) { return Math.max(0, f); }); manche(n, false); n.a.cases.forEach(function (f, c) { if (f >= 0) vibrer(c); }); eclat($('#gratte'), 'tape'); $('#entendu').textContent = n.a.nom; } else if (G.corde) { G.i = i; manche(n, true); vibrer(n.c); if (G.corde.archet) eclat($('.crin'), 'tire'); G.i = 0; }
    if (G.ins === 'flute') { G.trous = M.trous(n.m, J.allemande); trous(''); eclat($('.flute'), 'sonne'); $('#entendu').textContent = M.dire(n.m); }
  }
  S.auDepart = function () { if (G && G.marche) { arreter(); recommencer(); } };

  /* ---------- la fin d'une chanson ---------- */
  var VRAI = { xylo: 'En vrai : écoute cette chanson dans ta tête, et tape son rythme sur la table, du bout des doigts.', batterie: 'En vrai : un coussin, une boîte et deux cuillères en bois font une belle batterie.', flute: 'En vrai : souffle tout doucement, comme pour faire bouger une plume.', ukulele: 'En vrai : appuie du bout du doigt, tout près de la barrette.', guitare: 'En vrai : appuie du bout du doigt, tout près de la barrette.', violon: 'En vrai : ce manche est lisse. Au début, on colle souvent de petites bandes pour trouver la place des doigts.', erhu: 'En vrai : le doigt touche la corde en l’air, sans l’écraser contre le manche.', guzheng: 'En vrai : on porte de petits ongles collés aux doigts pour pincer.' };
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
  window.Instruments = { etat: function () { return G ? { ins: G.ins, chanson: G.c.id, k: G.k, i: G.i, n: G.P.length, attendu: G.P[G.i] || null, trous: G.trous, pose: G.pose, marche: !!G.marche, auto: !!G.auto, fini: !!G.fini, bons: G.bons, t0: G.t0, pas: G.pas, P: G.P, etoiles: etoiles } : { ins: '', etoiles: etoiles }; }, entrer: entrer };
})();
