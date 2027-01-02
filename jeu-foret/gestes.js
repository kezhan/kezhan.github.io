/* Les détectives de la forêt : les enquêtes où l'on agit, une par étape.
 *   lit       : apporter des feuilles au hérisson, puis chasser les nuages de l'hiver
 *   cachettes : cacher des noisettes, les retrouver sous la neige, compter les oubliées
 *   suivre    : suivre une piste, trace après trace
 *   carre     : soulever, compter les pattes, ranger ; puis deux calculs
 *   pelote    : tirer les os d'une pelote, les ranger ; puis compter les proies
 *   hauteur   : reculer jusqu'à voir l'arbre aussi haut que le bâton ; puis l'ombre, puis l'âge
 * X vient de jeu.js : la scène, la voix, les sons, les minuteries, la fin. */
(function () {
  'use strict';
  var G = {}, D = typeof window !== 'undefined' ? window.Dessins : null;
  function hasard(n) { return Math.floor(Math.random() * n); }
  function melange(t) { t = t.slice(); for (var i = t.length - 1, j, x; i > 0; i--) { j = hasard(i + 1); x = t[i]; t[i] = t[j]; t[j] = x; } return t; }
  function svg(l, h, s, c) { return '<svg class="dessin ' + (c || '') + '" viewBox="0 0 ' + l + ' ' + h + '" aria-hidden="true">' + s + '</svg>'; }
  function debout() { return innerHeight > innerWidth; }
  var SUITE = '<svg viewBox="0 0 24 24"><path d="M9 5l7 7-7 7" fill="none" stroke="currentColor" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/></svg>';

  /* ---------- le cadre commun : un plateau à la bonne taille, un mot d'aide, des commandes ---------- */
  function cadre(X, classe, ratio) {
    X.scene.className = 'scene sc-geste z-' + classe;
    X.scene.innerHTML = '<div class="geste"><div class="hote"><div class="plateau"></div></div><div class="cote"><p class="mot" role="status" hidden></p><div class="commandes"></div></div></div>';
    var hote = X.scene.querySelector('.hote'), P = X.scene.querySelector('.plateau'), mot = X.scene.querySelector('.mot'), C = X.scene.querySelector('.commandes'), c = { P: P, C: C, ratio: ratio };
    c.ajuster = function () {
      if (!P.isConnected) return; var r = typeof c.ratio === 'function' ? c.ratio() : c.ratio, L = hote.clientWidth, H = hote.clientHeight, l = Math.min(L, H * r); P.style.width = l + 'px'; P.style.height = l / r + 'px';
      if (c.sens !== debout()) { c.sens = debout(); if (c.tourner) c.tourner(); }
    };
    c.dit = function (t, k) { mot.className = 'mot ' + (k || ''); mot.textContent = X.typo(t); mot.hidden = false; void mot.offsetWidth; mot.classList.add('visible'); X.dire(t); c.ajuster(); };
    c.tais = function () { mot.hidden = true; c.ajuster(); };
    c.suite = function (f, nom) { C.innerHTML = '<button type="button" class="gros suite-geste">' + (nom || 'Suite') + SUITE + '</button>'; var fait = false; C.firstChild.onclick = function () { if (fait) return; fait = true; X.sons.clic(); f(); }; c.ajuster(); };
    c.sens = debout(); c.ajuster(); X.surTaille(c.ajuster); return c;
  }
  function place(x, y, l, h) { return 'left:' + x + '%;top:' + y + '%;width:' + l + '%' + (h ? ';height:' + h + '%' : ''); }

  /* ---------- un nombre à régler : moins, plus, valider ---------- */
  // o : { q, dessin, unite, bon, pas: [1, 10], max, aide, dit, ok }
  function regler(X, o, fini) {
    var c = cadre(X, 'regle', o.ratio || 1.5), v = 0, erreurs = 0, clos = false, pas = o.pas || [1, 10];
    X.scene.querySelector('.geste').classList.add('deux'); c.P.innerHTML = o.dessin;
    X.etat({ etape: 'regler', bon: o.bon, pas: pas }); X.consigne(o.q, '');
    var b = function (n) { return '<button type="button" class="cran" data-p="' + n + '" aria-label="' + (n < 0 ? 'Enlever ' : 'Ajouter ') + Math.abs(n) + '">' + (n < 0 ? '−' : '+') + Math.abs(n) + '</button>'; };
    c.C.innerHTML = '<div class="nombre"><output class="valeur">0</output><span class="unite">' + o.unite + '</span></div><div class="rang-pas">' + pas.slice().reverse().map(function (n) { return b(-n); }).join('') + pas.map(function (n) { return b(n); }).join('') + '</div><button type="button" class="gros valider-geste" disabled>Valider</button>';
    var sortie = c.C.querySelector('.valeur'), val = c.C.querySelector('.valider-geste');
    [].forEach.call(c.C.querySelectorAll('.cran'), function (z) { z.onclick = function () { if (clos) return; X.audio(); X.sons.clic(); v = Math.max(0, Math.min(o.max || 999, v + +z.dataset.p)); sortie.textContent = v; val.disabled = !v; }; });
    val.onclick = function () {
      if (clos || X.enPause()) return; X.audio();
      if (v === o.bon) { clos = true; X.sons.bon(); X.etat({ etape: 'juste' }); c.P.classList.add('juste'); c.dit(o.ok, 'bonne'); c.suite(fini); return; }
      erreurs++; X.rate(); X.souffler(900); c.dit(erreurs > 1 ? o.dit : o.aide, 'aide');
    };
    c.ajuster();
  }

  /* ═════════ ★ : le lit du hérisson ═════════ */
  var TEINTES = ['#e8843a', '#d2562c', '#f2c14e', '#c9762e', '#e0a13a', '#b9632a', '#dd6b33'];
  function feuille(i) { var t = TEINTES[i % TEINTES.length]; return svg(100, 100, '<g transform="rotate(' + (i * 47 % 70 - 35) + ' 50 50)"><path d="M50 96V74" stroke="#7a4a26" stroke-width="5" stroke-linecap="round"/><path d="M50 82C36 86 32 76 36 70 22 72 18 60 28 55 14 50 16 36 30 37 22 24 34 16 42 23 42 8 58 8 58 23 66 16 78 24 70 37 84 36 86 50 72 55 82 60 78 72 64 70 68 76 64 86 50 82Z" fill="' + t + '" stroke="#7a4a26" stroke-width="3"/><path d="M50 82V24M50 66 36 58M50 66 64 58M50 48 38 40M50 48 62 40" stroke="#7a4a26" stroke-width="2.6" fill="none" stroke-linecap="round"/></g>'); }
  function tas(n) { // le lit grandit feuille après feuille
    var s = '<ellipse cx="100" cy="104" rx="88" ry="13" fill="#26392b" opacity=".22"/>', P = [[40, 98], [160, 98], [72, 102], [130, 102], [100, 94], [54, 84], [146, 84], [84, 78], [118, 78], [100, 66], [70, 66], [132, 66]], k;
    for (k = 0; k < Math.min(P.length, n * 2); k++) s += '<path transform="translate(' + P[k][0] + ' ' + P[k][1] + ') rotate(' + (k * 53 % 120 - 60) + ')" d="M-34 0Q-14-20 8-15 30-9 36 2 16 17-6 13-24 10-34 0Z" fill="' + TEINTES[k % TEINTES.length] + '" stroke="#7a4a26" stroke-width="2.4"/>';
    return svg(200, 120, s);
  }
  G.lit = function (q, X) {
    var c = cadre(X, 'lit', function () { return debout() ? .82 : 1.9; }), n = 0, N = q.feuilles, phase = 0, nuages = 3, chut = 0;
    var couche = [[4, 48], [20, 12], [40, 30], [60, 8], [78, 26], [86, 50]], droit = [[8, 12], [40, 4], [74, 14], [14, 36], [70, 38], [42, 28]];
    c.P.innerHTML = '<div class="lit-tas" aria-hidden="true"></div><button type="button" class="lit-bete" aria-label="Le hérisson">' + D.animal('herisson') + '</button>' + couche.slice(0, N).map(function (p, i) { return '<button type="button" class="feuille-lit" aria-label="' + 'Une feuille' + '" data-i="' + i + '">' + feuille(i) + '</button>'; }).join('');
    var T = c.P.querySelector('.lit-tas'), B = c.P.querySelector('.lit-bete');
    c.tourner = function () { [].forEach.call(c.P.querySelectorAll('.feuille-lit'), function (b) { var p = (debout() ? droit : couche)[+b.dataset.i]; b.style.left = p[0] + '%'; b.style.top = p[1] + '%'; }); }; c.tourner();
    T.innerHTML = tas(0); X.etat({ etape: 'lit', reste: N }); X.consigne('Touche les feuilles pour faire le lit du hérisson.', D.animal('herisson'));
    function apporter(b) {
      if (b.disabled) return; b.disabled = true; X.audio(); X.sons.fouille(); b.classList.add('part'); X.versCentre(b, T, .7); n++; X.etat({ etape: 'lit', reste: N - n });
      X.plusTard(function () { b.remove(); T.innerHTML = tas(n); T.classList.remove('bond'); void T.offsetWidth; T.classList.add('bond'); }, 420);
      if (n === N) X.plusTard(dormir, 900);
    }
    [].forEach.call(c.P.querySelectorAll('.feuille-lit'), function (b) { b.onclick = function () { if (!b.dataset.glisse) apporter(b); }; X.glissable(b, { cibles: '.lit-tas, .lit-bete', surDepot: function () { apporter(b); return true; } }); });
    B.onclick = function () { if (phase !== 1) return; X.audio(); X.sons.souffle(); if (chut++ < 3) X.dire('Chut ! Il dort.'); };
    function dormir() {
      phase = 1; B.classList.add('dort'); X.sons.souffle(); X.consigne('Chut ! Le hérisson dort.', D.animal('herisson')); X.etat({ etape: 'dort' });
      X.plusTard(function () {
        X.saison('hiver'); c.P.classList.add('hiver');
        c.P.insertAdjacentHTML('beforeend', '<div class="lit-soleil" aria-hidden="true">' + svg(100, 100, '<g stroke="#ffb52e" stroke-width="7" stroke-linecap="round"><path d="M50 4v12M50 84v12M4 50h12M84 50h12M17 17l9 9M74 74l9 9M17 83l9-9M74 26l9-9"/></g><circle cx="50" cy="50" r="27" fill="#ffd447" stroke="#e9a520" stroke-width="3"/>') + '</div>' +
          [0, 1, 2].map(function (i) { return '<button type="button" aria-label="' + 'Un nuage' + '" class="nuage-lit n' + i + '">' + svg(120, 70, '<path d="M24 62Q4 60 6 44 8 30 24 31 26 10 48 9 66 8 73 24 90 17 99 32 116 33 115 48 113 62 96 62Z" fill="#dfe6f2" stroke="#7c8cab" stroke-width="4" stroke-linejoin="round"/>') + '</button>'; }).join(''));
        X.consigne('Chasse les nuages pour faire revenir le printemps !', D.animal('herisson')); X.etat({ etape: 'nuages', reste: 3 });
        [].forEach.call(c.P.querySelectorAll('.nuage-lit'), function (b, i) { b.onclick = function () { if (b.disabled) return; b.disabled = true; X.audio(); X.sons.vent(); b.classList.add('chasse', i === 2 ? 'droite' : 'gauche'); nuages--; X.etat({ etape: 'nuages', reste: nuages }); if (!nuages) X.plusTard(reveil, 800); }; });
      }, 2600);
    }
    function reveil() {
      phase = 2; X.saison('printemps'); c.P.classList.remove('hiver'); c.P.classList.add('printemps'); X.sons.trouve(); X.etat({ etape: 'reveil' });
      X.plusTard(function () { B.classList.remove('dort'); B.classList.add('debout'); X.sons.pop(); X.consigne('Bonjour ! Le hérisson se réveille au printemps.', D.animal('herisson')); }, 900);
      X.plusTard(function () { X.terminer(q); }, 4300);
    }
  };

  /* ═════════ 1 : les cachettes de l'écureuil ═════════ */
  var COINS = ['souche', 'champignon', 'rocher', 'ronce', 'buisson', 'pousse', 'fougere', 'tronc'], CACHES = ['souche', 'rocher', 'buisson', 'fougere', 'tronc'];
  var NOMS_COINS = { souche: 'La souche', champignon: 'Le champignon', rocher: 'Le rocher', ronce: 'La ronce', buisson: 'Le buisson', pousse: 'Le petit arbre', fougere: 'La fougère', tronc: 'Le tronc' };
  function bosse() { return svg(100, 40, '<path d="M6 36Q20 8 50 7T94 36Z" fill="#8a5f3a" stroke="#5a3d24" stroke-width="4" stroke-linejoin="round"/><path d="M30 24l6 5M52 17l6 6M68 26l6 4" stroke="#5a3d24" stroke-width="3.4" stroke-linecap="round"/>'); }
  function trou() { return svg(100, 40, '<ellipse cx="50" cy="24" rx="42" ry="13" fill="#5a3d24"/><ellipse cx="50" cy="27" rx="33" ry="8" fill="#3b2716"/>'); }
  function germe() { return svg(100, 100, '<path d="M18 94Q34 74 50 74T82 94Z" fill="#8a5f3a" stroke="#5a3d24" stroke-width="3"/><path d="M50 76V34" stroke="#4f8a34" stroke-width="6" stroke-linecap="round"/><path d="M50 50C30 52 18 42 16 24 36 22 48 32 50 50ZM50 42C52 24 64 12 86 12 86 32 72 44 50 42Z" fill="#8ed061" stroke="#3f7a2c" stroke-width="3.4" stroke-linejoin="round"/>'); }
  G.cachettes = function (q, X) {
    var N = 6, M = 3 + hasard(2), oubli = N - M, c = cadre(X, 'coins', function () { return debout() ? .72 : 1.95; }), phase = 'cacher', pris = [], mange = [], comptes = 0, vides = 0, ordre = melange(COINS);
    c.P.innerHTML = ordre.map(function (k, i) { return '<button type="button" class="coin" data-i="' + i + '" aria-label="' + NOMS_COINS[k] + '"><span class="coin-dessin">' + (CACHES.indexOf(k) >= 0 ? D.cachette(k) : D.objet(k)) + '</span><span class="coin-sol"></span></button>'; }).join('');
    c.C.innerHTML = '<div class="panier">' + D.animal('ecureuil') + '<span class="noix"></span></div>'; c.ajuster();
    c.tourner = function () { [].forEach.call(c.P.children, function (b, i) { var d = debout(), col = d ? 2 : 4; b.style.cssText = place((i % col) * 100 / col + (d ? 4 : 1), Math.floor(i / col) * 100 / (8 / col) + 2, 100 / col - (d ? 8 : 2), 100 / (8 / col) - 4); }); }; c.tourner();
    var noix = c.C.querySelector('.noix'), sol = function (b) { return b.querySelector('.coin-sol'); };
    function panier() { var n = phase === 'cacher' ? N - pris.length : mange.length, s = ''; for (var k = 0; k < (phase === 'cacher' ? N : M); k++) s += '<i class="' + (k < n ? '' : 'vide') + '">' + D.objet('noisette') + '</i>'; noix.innerHTML = s; }
    function marque() { X.etat({ etape: phase, pris: pris.slice(), mange: mange.slice(), M: M }); }
    panier(); marque(); X.consigne('Cache les ' + N + ' noisettes : une seule par cachette.', D.objet('noisette'));
    [].forEach.call(c.P.children, function (b, i) { b.onclick = function () {
      if (X.enPause()) return; X.audio();
      if (phase === 'cacher') {
        if (pris.indexOf(i) >= 0) { X.sons.oups(); b.classList.remove('non'); void b.offsetWidth; b.classList.add('non'); c.dit('Il y a déjà une noisette ici. Cherche une autre cachette.', 'aide'); return; }
        pris.push(i); X.sons.fouille(); c.tais(); sol(b).innerHTML = '<span class="tombe">' + D.objet('noisette') + '</span>'; X.plusTard(function () { sol(b).innerHTML = bosse(); X.sons.pop(); }, 480); panier(); marque();
        if (pris.length === N) { phase = 'attente'; X.plusTard(hiver, 1300); }
      } else if (phase === 'chercher') {
        if (b.classList.contains('fouillee')) return;
        b.classList.add('fouillee'); b.classList.remove('aide'); X.sons.fouille(); sol(b).innerHTML = trou(); X.souffler(500);
        if (pris.indexOf(i) < 0) { vides++; X.rate(true); c.dit('Rien ici ! Essaie une autre cachette.', 'aide'); if (vides > 1) { var z = pris.filter(function (k) { return mange.indexOf(k) < 0; })[0]; c.P.children[z].classList.add('aide'); } return; }
        mange.push(i); X.sons.trouve(); sol(b).innerHTML = trou() + '<span class="sort">' + D.objet('noisette') + '</span>'; c.tais(); panier(); marque();
        if (mange.length === M) { phase = 'attente'; X.plusTard(printemps, 1400); }
      } else if (phase === 'compter') {
        if (!b.classList.contains('germee') || b.classList.contains('comptee')) return;
        b.classList.add('comptee'); comptes++; X.sons.pose(); sol(b).insertAdjacentHTML('beforeend', '<b class="compte">' + comptes + '</b>'); X.dire(String(comptes)); marque();
        if (comptes === oubli) { phase = 'fini'; marque(); X.plusTard(function () { X.sons.bon(); c.dit(N + ' noisettes cachées, ' + M + ' mangées : il en restait ' + oubli + '. Elles poussent !', 'bonne'); c.suite(function () { X.terminer(q); }); }, 700); }
      }
    }; });
    function hiver() { X.saison('hiver'); c.P.classList.add('neige'); X.plusTard(function () { [].forEach.call(c.P.children, function (b) { sol(b).innerHTML = ''; }); phase = 'chercher'; panier(); marque(); X.consigne('C’est l’hiver, l’écureuil a faim. Retrouve ' + M + ' noisettes !', D.animal('ecureuil')); }, 900); }
    function printemps() {
      X.saison('printemps'); c.P.classList.remove('neige'); phase = 'compter';
      [].forEach.call(c.P.children, function (b, i) { b.classList.remove('aide', 'fouillee'); sol(b).innerHTML = ''; if (pris.indexOf(i) >= 0 && mange.indexOf(i) < 0) { b.classList.add('germee'); sol(b).innerHTML = germe(); } });
      c.C.innerHTML = ''; c.ajuster(); X.consigne('L’écureuil a oublié des noisettes. Touche chaque petite pousse pour les compter.', D.animal('ecureuil')); marque();
    }
  };

  /* ═════════ 2 : suivre une piste ═════════ */
  var TRACES = { renard: 'Ces traces sont celles du renard : quatre doigts et des griffes.', lapin: 'Ces traces sont celles du lapin : deux longues pattes devant, deux petites derrière.', ecureuil: 'Ces traces sont celles de l’écureuil : les deux petites pattes sont côte à côte.', chevreuil: 'Ces traces sont celles du chevreuil : deux sabots pointus.' };
  var PISTES = [
    { a: 'renard', q: 'Suis la piste du renard : touche à chaque fois la bonne trace.', ok: 'La piste mène au terrier : le renard est rentré chez lui !' },
    { a: 'ecureuil', q: 'Suis maintenant la piste de l’écureuil. Attention, le lapin bondit aussi !', ok: 'La piste s’arrête au pied de l’arbre. L’écureuil a grimpé : lève les yeux !' }];
  G.suivre = function (q, X) {
    var tour = 0;
    function piste() {
      var p = PISTES[tour], LONG = 5, c = cadre(X, 'suivre', function () { return debout() ? .68 : 1.85; }), voies = [], k = 0, clos = false, autres = Object.keys(TRACES).filter(function (x) { return x !== p.a; }), cols = [];
      for (var i = 0; i < LONG; i++) { var v; do { v = hasard(3); } while (i > 1 && v === voies[i - 1] && v === voies[i - 2]); voies.push(v); var m = melange(autres); if (p.a === 'ecureuil' && m.indexOf('lapin') > 1) m = ['lapin', m[0], m[1]]; cols.push([0, 1, 2].map(function (r) { return r === v ? p.a : m[r < v ? r : r - 1]; })); }
      // u : le long de la piste, w : en travers ; la feuille se tourne avec l'écran
      function xy(u, w) { return debout() ? [w, 100 - u] : [u, w]; }
      function U(i) { return 19 + i * 14.5; } function W(r) { return 18 + r * 32; }
      function petites(a, u0, w0, u1, w1, n, pale) {
        var A = xy(u0, w0), B = xy(u1, w1), L = debout() ? 680 : 1850, H = 1000, dx = (B[0] - A[0]) * L / 100, dy = (B[1] - A[1]) * H / 100, ang = Math.atan2(dy, dx) * 57.3 + 90, s = '', j, t;
        for (j = 1; j <= n; j++) { t = j / (n + 1); s += '<g transform="translate(' + (A[0] * L / 100 + dx * t).toFixed(1) + ' ' + (A[1] * H / 100 + dy * t).toFixed(1) + ') rotate(' + ang.toFixed(1) + ') translate(' + (a === 'renard' || a === 'chevreuil' ? j % 2 ? 9 : -9 : 0) + ' 0) scale(' + (a === 'lapin' ? .62 : .52) + ') translate(-50 -50)" opacity="' + (pale ? .42 : 1) + '">' + D.empreinteBrute(a) + '</g>'; }
        return s;
      }
      c.P.innerHTML = '<div class="neige-fond" aria-hidden="true"></div><div class="but" aria-hidden="true"></div><div class="depart" aria-hidden="true">' + D.animal(p.a) + '</div>';
      var fond = c.P.querySelector('.neige-fond'), but = c.P.querySelector('.but');
      function dessiner() {
        var d = debout(), L = d ? 680 : 1850, s = '<g fill="currentColor">', j, r;
        for (j = 0; j < k; j++) s += petites(p.a, j ? U(j - 1) : 4, j ? W(voies[j - 1]) : 50, U(j), W(voies[j]), 2);
        if (clos) s += petites(p.a, U(LONG - 1), W(voies[LONG - 1]), 92, 50, 2);
        for (j = 0; j < Math.min(k + 1, LONG); j++) for (r = 0; r < 3; r++) if (cols[j][r] !== p.a) s += petites(cols[j][r], U(j) - 3, W(r) + (r === 1 ? 14 : r ? 11 : -11), U(j) - 3, W(r) + (r === 1 ? 15 : r ? 12 : -12), 1, 1);
        fond.innerHTML = '<svg viewBox="0 0 ' + L + ' 1000" preserveAspectRatio="none">' + s + '</g></svg>';
        but.innerHTML = p.a === 'renard' ? D.abri('terrier') : svg(100, 130, '<path d="M40 128Q46 90 44 62h12q-2 30 4 66Z" fill="#7a5540" stroke="#4d3423" stroke-width="3"/><g fill="#3d7468" stroke="#26392b" stroke-width="3" stroke-linejoin="round"><path d="M50 4 82 52H68L92 92H8L32 52H18Z"/></g><path d="M50 4 62 22 50 18 40 22ZM18 52h14l8-10ZM82 52H68l-8-10Z" fill="#fff"/>');
        var b0 = xy(92, 50), d0 = xy(5, 50); but.style.left = b0[0] + '%'; but.style.top = b0[1] + '%'; var e = c.P.querySelector('.depart'); e.style.left = d0[0] + '%'; e.style.top = d0[1] + '%';
        [].forEach.call(c.P.querySelectorAll('.trace'), function (b) { var z = xy(U(+b.dataset.c), W(+b.dataset.r)); b.style.left = z[0] + '%'; b.style.top = z[1] + '%'; b.firstChild.style.transform = d ? '' : 'rotate(90deg)'; });
      }
      function colonne() {
        X.etat({ etape: 'suivre', tour: tour, k: k, bon: voies[k] });
        cols[k].forEach(function (a, r) {
          var b = document.createElement('button'); b.type = 'button'; b.className = 'trace'; b.dataset.c = k; b.dataset.r = r; b.setAttribute('aria-label', 'Trace ' + (r + 1)); b.innerHTML = '<span>' + D.empreinte(a) + '</span>'; c.P.appendChild(b);
          b.onclick = function () {
            if (clos || X.enPause() || +b.dataset.c !== k || b.classList.contains('eteinte')) return; X.audio();
            if (a !== p.a) { X.rate(); X.souffler(900); b.classList.add('eteinte'); c.dit(TRACES[a], 'aide'); return; }
            X.sons.pose(); c.tais(); [].forEach.call(c.P.querySelectorAll('.trace'), function (z) { if (+z.dataset.c === k) { z.disabled = true; if (z === b) z.classList.add('suivie'); else z.classList.add('eteinte'); } });
            k++; if (k === LONG) { clos = true; X.etat({ etape: 'trouve' }); dessiner(); arrivee(); } else { dessiner(); colonne(); }
          };
        });
        dessiner();
      }
      function arrivee() {
        X.plusTard(function () { but.insertAdjacentHTML('beforeend', '<span class="arrive-bete ' + p.a + '">' + D.animal(p.a) + '</span>'); X.sons.trouve(); c.dit(p.ok, 'bonne'); c.suite(function () { tour++; if (tour < PISTES.length) piste(); else X.terminer(q); }); }, 700);
      }
      c.tourner = dessiner; X.consigne(p.q, '<span class="modele">' + D.empreinte(p.a) + '</span>'); colonne();
    }
    piste();
  };

  /* ═════════ 3 : un mètre carré de forêt ═════════ */
  function pattes(l) { return '<path d="' + l + '" fill="none" stroke="#2f2018" stroke-width="3.4" stroke-linecap="round" stroke-linejoin="round"/>'; }
  var BETES = {
    fourmi: { nom: 'La fourmi', n: 6, s: function () { return pattes('M44 47 28 34 18 38M44 52 24 52 14 60M45 57 30 72 24 84M56 47 72 34 82 38M56 52 76 52 86 60M55 57 70 72 76 84') + pattes('M46 22 36 10M54 22 64 10') + '<ellipse cx="50" cy="28" rx="11" ry="10" fill="#8a3d22"/><ellipse cx="50" cy="51" rx="8" ry="13" fill="#a34c2a"/><ellipse cx="50" cy="78" rx="15" ry="18" fill="#6e2e1a"/><circle cx="45" cy="26" r="2.4" fill="#fff"/><circle cx="55" cy="26" r="2.4" fill="#fff"/>'; } },
    carabe: { nom: 'Le carabe', n: 6, s: function () { return pattes('M36 38 18 28 12 16M33 56 12 56 6 66M36 72 18 84 14 96M64 38 82 28 88 16M67 56 88 56 94 66M64 72 82 84 86 96') + pattes('M45 14 34 4M55 14 66 4') + '<ellipse cx="50" cy="19" rx="10" ry="9" fill="#1f3b4a"/><ellipse cx="50" cy="34" rx="16" ry="10" fill="#28566b"/><ellipse cx="50" cy="66" rx="21" ry="28" fill="#2f6f86"/><path d="M50 40V93M40 46v38M60 46v38" stroke="#17323f" stroke-width="2.4"/>'; } },
    araignee: { nom: 'L’araignée', n: 8, s: function () { return pattes('M43 36 26 20 20 4M42 41 20 34 6 22M42 46 20 52 6 66M43 51 28 70 20 90M57 36 74 20 80 4M58 41 80 34 94 22M58 46 80 52 94 66M57 51 72 70 80 90') + '<circle cx="50" cy="42" r="11" fill="#7d6248"/><ellipse cx="50" cy="70" rx="17" ry="20" fill="#98795a"/><path d="M50 54v30M42 64l8 6 8-6M42 75l8 6 8-6" stroke="#5e4630" stroke-width="2.6" fill="none"/><circle cx="46" cy="36" r="2.2" fill="#fff"/><circle cx="54" cy="36" r="2.2" fill="#fff"/>'; } },
    cloporte: { nom: 'Le cloporte', n: 14, s: function () { var l = '', k, y; for (k = 0; k < 7; k++) { y = 26 + k * 9; l += 'M32 ' + y + 'L15 ' + (y + (k - 2) * 1.6).toFixed(1) + 'M68 ' + y + 'L85 ' + (y + (k - 2) * 1.6).toFixed(1); } var s = pattes(l) + pattes('M43 13 33 4M57 13 67 4'); for (k = 0; k < 7; k++) s += '<path d="M29 ' + (30 + k * 9) + 'Q50 ' + (12 + k * 9) + ' 71 ' + (30 + k * 9) + 'L' + (70 - k * .8) + ' ' + (33 + k * 9) + 'Q50 ' + (26 + k * 9) + ' ' + (30 + k * .8) + ' ' + (33 + k * 9) + 'Z" fill="' + (k % 2 ? '#8b92a0' : '#727a8a') + '" stroke="#454c5a" stroke-width="2"/>'; return s + '<ellipse cx="50" cy="17" rx="13" ry="7" fill="#727a8a" stroke="#454c5a" stroke-width="2"/><path d="M36 88Q50 78 64 88L50 97Z" fill="#727a8a" stroke="#454c5a" stroke-width="2"/>'; } },
    ver: { nom: 'Le ver de terre', n: 0, s: function () { return '<path d="M14 72C26 40 40 88 54 58S74 26 88 40" fill="none" stroke="#b5675c" stroke-width="13" stroke-linecap="round"/><path d="M14 72C26 40 40 88 54 58S74 26 88 40" fill="none" stroke="#d98a7c" stroke-width="8" stroke-linecap="round"/><path d="M50 62 57 54" stroke="#c26a5e" stroke-width="12"/>'; } },
    escargot: { nom: 'L’escargot', n: 0, s: function () { return '<path d="M8 82Q40 90 76 82 92 76 90 58 88 50 80 54 76 66 62 68L20 74Z" fill="#c9a878" stroke="#7a5a34" stroke-width="3" stroke-linejoin="round"/><path d="M84 54 80 38M90 56 94 40" stroke="#7a5a34" stroke-width="3.4" stroke-linecap="round"/><circle cx="80" cy="36" r="3.4" fill="#2f2018"/><circle cx="94" cy="38" r="3.4" fill="#2f2018"/><circle cx="44" cy="50" r="27" fill="#b9793f" stroke="#6b421f" stroke-width="3.4"/><path d="M44 50q7-2 7 6t-13 6-12-16 20-14 18 22" fill="none" stroke="#6b421f" stroke-width="3.6" stroke-linecap="round"/>'; } }
  };
  function bete(b) { return svg(100, 100, BETES[b].s()); }
  var COUVERTS = [
    '<path d="M12 78Q8 46 34 36 60 24 82 44 98 62 88 80 50 94 12 78Z" fill="#9aa3ab" stroke="#5a636b" stroke-width="4"/><path d="M30 52q12-10 26-8M66 62q10 2 12 10" stroke="#c6cdd3" stroke-width="4" fill="none" stroke-linecap="round"/>',
    '<path d="M6 62Q30 30 60 40 88 50 94 66 60 84 30 78Z" fill="#8fb45a" stroke="#4d6b2a" stroke-width="3.6"/><path d="M10 62Q50 54 90 66M34 46l8 12M58 44l4 14M40 74l6-14M64 76l2-14" stroke="#4d6b2a" stroke-width="2.8" fill="none"/><path d="M20 84Q40 62 74 74 86 80 88 88 50 98 20 84Z" fill="#c9923e" stroke="#7a5220" stroke-width="3.4"/>',
    '<path d="M6 46H94V74H6Z" fill="#7a5540" stroke="#4d3423" stroke-width="4" stroke-linejoin="round"/><ellipse cx="94" cy="60" rx="7" ry="14" fill="#d9b98a" stroke="#4d3423" stroke-width="3.4"/><path d="M14 54h26M48 52h24M22 64h34M64 66h18" stroke="#4d3423" stroke-width="3" stroke-linecap="round"/><path d="M12 46q12-12 26 0" fill="#7fb24e"/>'];
  G.carre = function (q, X) {
    var nf = 2 + hasard(2), nc = 5 - nf, liste = melange([].concat(nf === 3 ? ['fourmi', 'fourmi', 'fourmi'] : ['fourmi', 'fourmi'], nc === 3 ? ['cloporte', 'cloporte', 'cloporte'] : ['cloporte', 'cloporte'], ['carabe', 'araignee', 'ver', 'escargot']));
    var c = cadre(X, 'carre', 1), su = {}, enMain = null, reste = 9, erreurs = 0, BACS = [0, 6, 8, 14];
    X.scene.querySelector('.geste').classList.add('deux');
    c.P.innerHTML = '<div class="ficelle" aria-hidden="true"></div>' + liste.map(function (b, i) { return '<button type="button" class="couvert" data-i="' + i + '" style="' + place(4 + (i % 3) * 31.5, 4 + Math.floor(i / 3) * 31.5, 29, 29) + '" aria-label="Soulever"><span class="dessous">' + bete(b) + '</span><span class="dessus">' + svg(100, 100, COUVERTS[(i * 2 + Math.floor(i / 3)) % 3]) + '</span></button>'; }).join('');
    c.C.innerHTML = '<div class="examen"><div class="sous-loupe"></div><p class="nom-bete">Soulève une cachette</p></div><div class="bacs-pattes">' + BACS.map(function (n) { return '<button type="button" class="bac-pattes" data-n="' + n + '"><b>' + (n ? n + ' pattes' : 'Pas de pattes') + '</b><span class="tri"></span></button>'; }).join('') + '</div>';
    var loupe = c.C.querySelector('.sous-loupe'), nom = c.C.querySelector('.nom-bete'), etat = function () { X.etat({ etape: 'carre', main: enMain && enMain.b, n: enMain && BETES[enMain.b].n, connue: !!(enMain && su[enMain.b]), reste: reste }); };
    etat(); X.consigne('Soulève tout dans ce mètre carré, et range chaque bête d’après son nombre de pattes.', '<span class="mini-loupe">' + X.loupe + '</span>'); c.ajuster();
    function ranger() {
      var b = enMain.b, n = BETES[b].n, k = c.C.querySelector('.bac-pattes[data-n="' + n + '"]'), l = enMain.c;
      k.querySelector('.tri').insertAdjacentHTML('beforeend', '<i>' + bete(b) + '</i>'); k.classList.remove('aide', 'bond'); void k.offsetWidth; k.classList.add('bond'); l.classList.add('vide'); su[b] = 1; enMain = null; reste--; erreurs = 0; etat();
      if (!reste) X.plusTard(compter, 1500);
    }
    [].forEach.call(c.P.querySelectorAll('.couvert'), function (l) { l.onclick = function () {
      if (enMain || l.classList.contains('leve')) return; X.audio(); X.sons.fouille(); var b = liste[+l.dataset.i]; l.classList.add('leve'); l.disabled = true; enMain = { b: b, c: l }; loupe.innerHTML = bete(b); nom.textContent = BETES[b].nom; etat();
      if (su[b]) { c.dit('Encore ! ' + BETES[b].nom + ' : ' + (BETES[b].n ? BETES[b].n + ' pattes.' : 'pas de pattes.'), 'bonne'); X.plusTard(function () { X.sons.pose(); ranger(); }, 500); } else { c.tais(); X.dire(BETES[b].nom + '. Combien de pattes ?'); }
    }; });
    [].forEach.call(c.C.querySelectorAll('.bac-pattes'), function (k) { k.onclick = function () {
      if (X.enPause()) return; X.audio(); if (!enMain) { c.dit('Soulève d’abord une pierre, une feuille ou un bout de bois.', 'aide'); return; } var b = enMain.b, n = BETES[b].n; if (su[b]) return;
      if (+k.dataset.n === n) { X.sons.bon(); c.dit(BETES[b].nom + ' : ' + { fourmi: '6 pattes, c’est un insecte.', carabe: '6 pattes, c’est un insecte.', araignee: '8 pattes, ce n’est pas un insecte.', cloporte: '14 pattes. C’est un cousin des crabes et des crevettes !', ver: 'pas de pattes. Il rampe dans la terre.', escargot: 'pas de pattes. Il glisse sur son pied.' }[b], 'bonne'); ranger(); return; }
      erreurs++; X.rate(); X.souffler(900); c.dit(n ? erreurs > 1 ? 'De chaque côté, il y a ' + n / 2 + ' pattes. Les antennes, sur la tête, ne comptent pas.' : 'Compte les pattes d’un seul côté, puis ajoute l’autre côté.' : 'Regarde bien sous son corps : vois-tu des pattes ?', 'aide'); if (erreurs > 1) c.C.querySelector('.bac-pattes[data-n="' + n + '"]').classList.add('aide');
    }; });
    function compter() {
      var d = function (b, n) { var s = ''; for (var i = 0; i < n; i++) s += '<span>' + bete(b) + '</span>'; return '<div class="groupe">' + s + '</div>'; };
      regler(X, { q: 'Dans ton carré, il y a ' + nf + ' fourmis. Combien de pattes ont-elles en tout ?', dessin: d('fourmi', nf), unite: 'pattes', bon: nf * 6, aide: 'Chaque fourmi a 6 pattes. Compte 6, puis encore 6…', dit: nf + ' fois 6 pattes, cela fait ' + nf * 6 + '.', ok: nf + ' × 6 = ' + nf * 6 + ' pattes. Tous les insectes ont 6 pattes.' }, function () {
        regler(X, { q: 'Ton carré contient ' + nc + ' cloportes. Imagine 10 carrés pareils : combien de cloportes en tout ?', dessin: '<div class="dix">' + '<span>' + d('cloporte', nc) + '</span>' + new Array(10).join('<span></span>') + '</div>', unite: 'cloportes', bon: nc * 10, aide: 'Il y a ' + nc + ' cloportes dans chaque carré, et 10 carrés.', dit: '10 fois ' + nc + ', cela fait ' + nc * 10 + '.', ok: '10 × ' + nc + ' = ' + nc * 10 + '. On compte un petit carré, puis on imagine le reste : c’est une estimation.' }, function () { X.terminer(q); });
      });
    }
  };

  /* ═════════ 4 : la pelote de la chouette ═════════ */
  var OS = {
    crane: { nom: 'Crânes', un: 'un crâne', s: '<path d="M8 58Q10 30 40 24 70 18 86 38 94 50 82 60L60 66 54 76H30L26 66Q10 68 8 58Z" fill="#f4ead2" stroke="#6b5a3c" stroke-width="4" stroke-linejoin="round"/><ellipse cx="44" cy="46" rx="10" ry="9" fill="#6b5a3c"/><path d="M10 60q-4 12 6 16l2-12Z" fill="#e8a34a" stroke="#6b5a3c" stroke-width="3"/><path d="M32 76v7M40 76v7M48 76v7" stroke="#6b5a3c" stroke-width="4" stroke-linecap="round"/>', aide: 'C’est tout rond, avec un grand trou pour l’œil.' },
    machoire: { nom: 'Demi-mâchoires', un: 'une demi-mâchoire', s: '<path d="M6 44Q12 66 40 70L66 68 82 82 90 76 82 58 92 36 82 32 70 48Q40 54 22 46 14 32 6 44Z" fill="#f4ead2" stroke="#6b5a3c" stroke-width="4" stroke-linejoin="round"/><path d="M36 51v-9M45 52v-9M54 51v-9" stroke="#6b5a3c" stroke-width="5" stroke-linecap="round"/><path d="M7 46Q4 32 14 26" stroke="#e8a34a" stroke-width="6" fill="none" stroke-linecap="round"/>', aide: 'Regarde : cet os porte des dents.' },
    cote: { nom: 'Côtes', un: 'une côte', s: '<path d="M18 82C14 40 40 14 84 20" fill="none" stroke="#6b5a3c" stroke-width="13" stroke-linecap="round"/><path d="M18 82C14 40 40 14 84 20" fill="none" stroke="#f4ead2" stroke-width="6.500" stroke-linecap="round"/>', aide: 'C’est un os tout fin et courbé, comme un arc.' },
    patte: { nom: 'Os des pattes', un: 'un os de patte', s: '<path d="M24 76 72 28" stroke="#6b5a3c" stroke-width="18" stroke-linecap="round"/><g fill="#f4ead2" stroke="#6b5a3c" stroke-width="4"><circle cx="18" cy="72" r="10"/><circle cx="30" cy="84" r="10"/><circle cx="68" cy="20" r="10"/><circle cx="82" cy="32" r="10"/></g><path d="M24 76 72 28" stroke="#f4ead2" stroke-width="11" stroke-linecap="round"/>', aide: 'C’est un os long et droit, avec une boule à chaque bout.' }
  };
  var CAS = [[2, 5, 3], [3, 4, 3], [1, 3, 2], [2, 7, 4], [2, 6, 3]];   // crânes, demi-mâchoires, et le plus petit nombre de mulots possible
  function os(k) { return svg(100, 100, OS[k].s); }
  function pelote(reste, total) {
    var t = .62 + .38 * reste / total, s = '<ellipse cx="100" cy="128" rx="' + 84 * t + '" ry="10" fill="#26392b" opacity=".2"/><g transform="translate(100 76) scale(' + t.toFixed(3) + ') translate(-100 -76)"><path d="M16 84Q10 46 48 32 92 14 142 26 190 38 186 78 184 116 138 124 80 134 42 120 20 110 16 84Z" fill="#8d8578" stroke="#55503f" stroke-width="5"/>', k;
    for (k = 0; k < 34; k++) { var a = k * 2.4, r = Math.sqrt(k / 34), x = 100 + 74 * r * Math.cos(a), y = 76 + 42 * r * Math.sin(a); s += '<path d="M' + x.toFixed(1) + ' ' + y.toFixed(1) + 'q7-' + (5 + k % 5) + ' 15-1" stroke="' + (k % 3 ? '#6b6454' : '#b5ad9d') + '" stroke-width="3" fill="none" stroke-linecap="round"/>'; }
    if (reste > 0) s += '<path d="M58 60l22-10M126 92l18 8M104 44l10 12" stroke="#f4ead2" stroke-width="7" stroke-linecap="round"/>'; return svg(200, 142, s + '</g>');
  }
  G.pelote = function (q, X) {
    var cas = CAS[hasard(CAS.length)], nC = cas[0], nM = cas[1], n = cas[2], kinds = ['crane', 'machoire', 'cote', 'patte'], l = [], i, erreurs = 0, su = {}, main = null, total;
    for (i = 0; i < nC; i++) l.push('crane'); for (i = 0; i < nM; i++) l.push('machoire'); l.push('cote', 'cote', 'patte', 'patte'); l = melange(l); total = l.length;
    var c = cadre(X, 'pelote', function () { return debout() ? 1.9 : 1.15; }); X.scene.querySelector('.geste').classList.add('deux');
    c.P.innerHTML = '<button type="button" class="la-pelote" aria-label="Tirer un os avec la pince"></button><div class="pince" aria-hidden="true"></div>';
    c.C.innerHTML = '<div class="feuille-os">' + kinds.map(function (k) { return '<button type="button" class="bac-os" data-k="' + k + '"><b>' + OS[k].nom + '</b><span class="tri"></span><em></em></button>'; }).join('') + '</div>'; c.ajuster();
    var P = c.P.querySelector('.la-pelote'), pince = c.P.querySelector('.pince'), etat = function () { X.etat({ etape: 'pelote', main: main, connue: !!su[main], reste: l.length }); }; P.innerHTML = pelote(l.length, total); etat();
    X.consigne('La chouette a recraché cette pelote. Touche-la pour tirer un os, puis range-le sur la feuille.', D.animal('chouette'));
    function ranger() { var k = main, b = c.C.querySelector('.bac-os[data-k="' + k + '"]'), t = b.querySelector('.tri'); t.insertAdjacentHTML('beforeend', '<i>' + os(k) + '</i>'); b.querySelector('em').textContent = t.children.length; b.classList.remove('aide', 'bond'); void b.offsetWidth; b.classList.add('bond'); su[k] = 1; main = null; erreurs = 0; pince.innerHTML = ''; pince.classList.remove('tient'); etat(); if (!l.length) { P.disabled = true; X.plusTard(compter, 1500); } }
    P.onclick = function () {
      if (main || !l.length) { if (main) c.dit('Range d’abord l’os que tu tiens.', 'aide'); return; } X.audio(); X.sons.fouille(); main = l.pop(); P.innerHTML = pelote(l.length, total); pince.innerHTML = os(main); pince.classList.remove('tient'); void pince.offsetWidth; pince.classList.add('tient'); etat();
      if (su[main]) { c.dit('Encore ' + OS[main].un + ' !', 'bonne'); X.plusTard(function () { X.sons.pose(); ranger(); }, 550); } else c.tais();
    };
    [].forEach.call(c.C.querySelectorAll('.bac-os'), function (b) { b.onclick = function () {
      if (X.enPause()) return; X.audio(); if (!main) { c.dit('Touche d’abord la pelote pour tirer un os.', 'aide'); return; } if (su[main]) return;
      if (b.dataset.k === main) { X.sons.bon(); c.tais(); ranger(); return; } erreurs++; X.rate(); X.souffler(900); c.dit(OS[main].aide, 'aide'); if (erreurs > 1) c.C.querySelector('.bac-os[data-k="' + main + '"]').classList.add('aide');
    }; });
    function compter() {
      var d = '<div class="releve"><span class="mulot-entier">' + D.animal('mulot') + '<small>1 crâne, 2 demi-mâchoires</small></span><div class="groupe os">' + new Array(nC + 1).join('<span>' + os('crane') + '</span>') + '</div><div class="groupe os">' + new Array(nM + 1).join('<span>' + os('machoire') + '</span>') + '</div></div>', max = Math.max(nC, Math.ceil(nM / 2));
      regler(X, { q: 'Tu as trouvé ' + nC + (nC > 1 ? ' crânes' : ' crâne') + ' et ' + nM + ' demi-mâchoires. Combien de mulots la chouette a-t-elle mangés, au moins ?', dessin: d, unite: 'mulots', pas: [1], bon: n, aide: 'Un mulot a un seul crâne, mais deux demi-mâchoires. Certains os ont pu se casser ou se perdre.', dit: 'Regroupe les demi-mâchoires deux par deux : il en faut ' + max + (nM % 2 ? ' paires, dont une incomplète.' : ' paires.'),
        ok: nC === n ? nC + ' crânes : il y avait donc au moins ' + n + ' mulots.' : 'Avec ' + nM + ' demi-mâchoires, il y avait au moins ' + n + ' mulots. Il manque donc ' + (n - nC > 1 ? n - nC + ' crânes.' : 'un crâne.') }, function () {
        regler(X, { q: 'Imagine que la chouette recrache une pelote comme celle-ci chaque jour. Combien de mulots mange-t-elle en 30 jours ?', dessin: '<div class="releve mois"><span class="mulot-entier">' + pelote(5, 5) + '<small>' + n + ' mulots</small></span><b class="fois">× 30</b></div>', unite: 'mulots', bon: n * 30, aide: 'Une pelote par jour, ' + n + ' mulots dans chaque pelote. Calcule d’abord pour 10 jours.', dit: 'En 10 jours : ' + n * 10 + ' mulots. En 30 jours, trois fois plus.', ok: '30 × ' + n + ' = ' + n * 30 + ' mulots. En lisant ses pelotes, on sait ce que mange la chouette sans jamais la déranger.' }, function () { X.terminer(q); });
      });
    }
  };

  /* ═════════ 5 : la hauteur d'un arbre ═════════ */
  var OMBRES = [[1.5, '1,5', 18, 12], [2, '2', 18, 9], [0.5, '0,5', 6, 12], [1.5, '1,5', 12, 8], [2, '2', 22, 11]];   // ombre du bâton de 1 m (nombre, écrit), ombre de l'arbre, sa hauteur
  function grandArbre(x, y, h) { var e = h / 210; return '<g transform="translate(' + x + ' ' + y + ') scale(' + e.toFixed(4) + ')"><path d="M-9 0Q-6-50-5-90H5Q6-50 9 0Z" fill="#7a5540"/><g fill="#3b8a40"><circle cx="-32" cy="-112" r="30"/><circle cx="34" cy="-116" r="31"/></g><g fill="#4fa24a"><circle cx="0" cy="-140" r="42"/><circle cx="0" cy="-94" r="26"/></g><g fill="#6dba58"><circle cx="-14" cy="-168" r="27"/><circle cx="12" cy="-180" r="30"/></g></g>'; }
  G.hauteur = function (q, X) {
    var H = 7 + hasard(7), d = H > 10 ? 5 : 15, erreurs = 0, clos = false, c = cadre(X, 'hauteur', function () { return debout() ? 1.16 : 1.5; }); X.scene.querySelector('.geste').classList.add('deux');
    // 1 mètre = U unités ; l'arbre est en x = XA ; l'œil est à 1,3 m
    var U = 27, XA = 485, Y = 470, OEIL = 1.3;
    c.P.innerHTML = '<svg class="dessin vue" viewBox="0 0 600 530" aria-hidden="true"></svg><input type="range" class="distance" min="3" max="17" step="1" value="' + d + '" aria-label="Distance entre toi et l’arbre">';
    c.C.innerHTML = '<div class="nombre"><output class="valeur"></output><span class="unite">m</span></div><div class="rang-pas"><button type="button" class="cran large" data-p="1">Reculer</button><button type="button" class="cran large" data-p="-1">Avancer</button></div><button type="button" class="gros valider-geste">C’est aligné</button>'; c.ajuster();
    var V = c.P.querySelector('.vue'), R = c.P.querySelector('input'), sortie = c.C.querySelector('.valeur');
    function dessiner() {
      var x = XA - d * U, yo = Y - OEIL * U, bras = 1.25 * U, s = '<rect x="-300" y="' + Y + '" width="1200" height="300" fill="#6ab44e"/><path d="M0 ' + Y + 'H600" stroke="#3f8a34" stroke-width="4"/>' + grandArbre(XA, Y, H * U), k, xb = x + bras, f = bras / (XA - x), yb = yo + (Y - yo) * f, yh = yo + (Y - d * U - yo) * f;
      for (k = 0; k <= 17; k++) s += '<path d="M' + (XA - k * U) + ' ' + (Y + 2) + 'v' + (k % 5 ? 9 : 16) + '" stroke="#26392b" stroke-width="' + (k % 5 ? 2.4 : 4) + '"/>' + (k % 5 ? '' : '<text x="' + (XA - k * U) + '" y="' + (Y + 46) + '" text-anchor="middle" font-size="27" font-weight="800" fill="#26392b">' + k + '</text>');
      s += '<path d="M' + x + ' ' + yo + 'L' + XA + ' ' + Y + 'M' + x + ' ' + yo + 'L' + XA + ' ' + (Y - d * U) + '" stroke="#d9483a" stroke-width="3.6" stroke-dasharray="10 7" fill="none"/><path d="M' + (XA - 18) + ' ' + (Y - d * U) + 'h36" stroke="#d9483a" stroke-width="5" stroke-linecap="round"/>';
      s += '<path d="M' + x + ' ' + (yo + 14) + 'L' + xb + ' ' + ((yb + yh) / 2).toFixed(1) + '" stroke="#e0a878" stroke-width="6" stroke-linecap="round"/><path d="M' + xb + ' ' + yb.toFixed(1) + 'V' + yh.toFixed(1) + '" stroke="#5a3d24" stroke-width="6" stroke-linecap="round"/>';
      s += '<path d="M' + (x - 6) + ' ' + Y + 'V' + (Y - 14) + 'M' + (x + 4) + ' ' + Y + 'V' + (Y - 14) + '" stroke="#2f4a86" stroke-width="6" stroke-linecap="round"/><rect x="' + (x - 10) + '" y="' + (yo + 7) + '" width="18" height="' + (Y - yo - 19) + '" rx="7" fill="#e8743b"/><circle cx="' + (x - 3) + '" cy="' + (yo - 2) + '" r="10" fill="#e0a878"/><path d="M' + (x - 13) + ' ' + (yo - 3) + 'q2-13 13-10 5 1 5 6-9-2-13 2Z" fill="#4d3423"/><circle cx="' + (x + 3) + '" cy="' + yo + '" r="2" fill="#26392b"/>';
      V.innerHTML = s; sortie.textContent = d; R.value = d; X.etat({ etape: 'hauteur', d: d, bon: H });
    }
    function aller(v) { if (clos) return; d = Math.max(3, Math.min(17, v)); dessiner(); }
    dessiner(); X.consigne('Tends ton bâton et recule : trouve l’endroit où il cache l’arbre exactement, du pied jusqu’à la cime.', '<span class="mini-loupe">' + X.loupe + '</span>');
    // l'arbre est à droite : vers la gauche, on recule. Le curseur reste là pour le clavier ; le doigt glisse sur tout le dessin.
    var tient = false, vers = function (e) { var r = V.getBoundingClientRect(); aller(Math.round((XA - (e.clientX - r.left) * 600 / r.width) / U)); };
    V.addEventListener('pointerdown', function (e) { X.audio(); tient = true; try { V.setPointerCapture(e.pointerId); } catch (z) { /* rien */ } vers(e); }); V.addEventListener('pointermove', function (e) { if (tient) vers(e); }); V.addEventListener('pointerup', function () { tient = false; }); V.addEventListener('pointercancel', function () { tient = false; });
    R.addEventListener('input', function () { aller(+R.value); });
    [].forEach.call(c.C.querySelectorAll('.cran'), function (b) { b.onclick = function () { X.audio(); X.sons.clic(); aller(d + +b.dataset.p); }; });
    c.C.querySelector('.valider-geste').onclick = function () {
      if (clos || X.enPause()) return; X.audio();
      if (d === H) { clos = true; X.sons.bon(); X.etat({ etape: 'juste' }); c.dit('Ton bâton est aussi long que ton bras. Alors la hauteur de l’arbre est égale à la distance : ' + H + ' m !', 'bonne'); c.suite(ombre); return; }
      erreurs++; X.rate(); X.souffler(900); c.dit(d > H ? 'Le bâton dépasse au-dessus de l’arbre. Avance un peu.' : 'La cime dépasse au-dessus du bâton. Recule un peu.', 'aide');
    };
    function ombre() {
      var o = OMBRES[hasard(OMBRES.length)], h = o[3], k = Math.min(24, 380 / o[2], 250 / h), y = 300, xa = 470, a = [25, 30, 40, 50][hasard(4)];
      var s = '<rect x="-300" y="' + y + '" width="1200" height="300" fill="#6ab44e"/><circle cx="560" cy="44" r="26" fill="#ffd447"/><path d="M' + xa + ' ' + (y + 12) + 'H' + (xa - o[2] * k) + '" stroke="#2f5a2a" stroke-width="16" stroke-linecap="round" opacity=".75"/>' + grandArbre(xa, y + 8, h * k) + '<path d="M' + xa + ' ' + (y + 40) + 'H' + (xa - o[2] * k) + 'm0-9v18M' + xa + ' ' + (y + 31) + 'v18" stroke="#26392b" stroke-width="4" fill="none"/><text x="' + (xa - o[2] * k / 2) + '" y="' + (y + 78) + '" text-anchor="middle" font-size="30" font-weight="800" fill="#26392b">' + o[2] + ' m</text>';
      s += '<rect x="14" y="14" width="210" height="130" rx="16" fill="#fdf6e3" stroke="#26392b" stroke-width="4"/><path d="M170 98V44" stroke="#5a3d24" stroke-width="8" stroke-linecap="round"/><path d="M170 100h-' + (54 * o[0]) + '" stroke="#2f5a2a" stroke-width="9" stroke-linecap="round" opacity=".75"/><text x="182" y="80" font-size="25" font-weight="800" fill="#26392b">1 m</text><text x="' + (170 - 27 * o[0]) + '" y="132" text-anchor="middle" font-size="25" font-weight="800" fill="#26392b">' + o[1] + ' m</text>';
      regler(X, { q: 'À la même heure, un bâton de 1 m a une ombre de ' + o[1] + ' m. L’ombre de cet arbre mesure ' + o[2] + ' m. Quelle est sa hauteur ?', dessin: svg(600, 400, s), unite: 'm', bon: h, aide: 'L’ombre du bâton est ' + { 2: 'deux fois plus longue', 1.5: 'une fois et demie plus longue', 0.5: 'deux fois plus courte' }[o[0]] + ' que le bâton. C’est pareil pour l’arbre.', dit: 'Cherche le nombre qui, multiplié par ' + o[1] + ', donne ' + o[2] + '.', ok: h + ' × ' + o[1] + ' = ' + o[2] + '. L’arbre mesure ' + h + ' m.' }, function () {
        var ans = h * 100 / a; if (ans !== Math.round(ans)) { a = 50; ans = h * 2; }
        regler(X, { q: 'Imagine que cet arbre de ' + h + ' m a grandi de ' + a + ' cm chaque année. Quel âge a-t-il ?', dessin: svg(600, 400, '<rect x="-300" y="340" width="1200" height="300" fill="#6ab44e"/>' + grandArbre(300, 346, 300) + '<path d="M430 346V46M416 346h28M416 46h28" stroke="#26392b" stroke-width="5" fill="none"/><text x="456" y="208" font-size="38" font-weight="800" fill="#26392b">' + h + ' m</text>'), unite: 'ans', bon: ans, aide: 'Mets tout en centimètres : ' + h + ' m, c’est ' + h * 100 + ' cm.', dit: 'Cherche combien de fois ' + a + ' cm il y a dans ' + h * 100 + ' cm.', ok: h * 100 + ' ÷ ' + a + ' = ' + ans + ' ans. En vrai, un arbre ne grandit pas autant chaque année : pour son âge, on compte les cernes.' }, function () { X.terminer(q); });
      });
    }
  };

  if (typeof module !== 'undefined' && module.exports) module.exports = { gestes: Object.keys(G), BETES: BETES, TRACES: TRACES, PISTES: PISTES, CAS: CAS, OMBRES: OMBRES }; else window.GestesForet = G;
})();
