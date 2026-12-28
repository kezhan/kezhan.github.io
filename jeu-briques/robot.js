/* « Le robot, c'est un grand » : l'enfant pose des briques de couleur, chacune est un ordre, un grand obéit sur le tapis ; puis la même rangée se joue à l'écran, et l'on compare.
 * La carte d'abord (tout est ouvert), puis : devine où il s'arrête ; répare la brique qui se trompe ; raccourcis avec « répète » ; en vrai ; moteur, capteur, si… alors, répète, pour n'importe quel matériel ; trois histoires vraies.
 * Les règles et les tirages : lois-robot.js ; les preuves : outils/preuves-robot.js ; d'où viennent les histoires : SOURCES.md. Pas de 3D : le tapis est dans #tapis, une rangée de briques dessous. X.etat sert aux robots d'essai. */
(function (monde) {
  'use strict';
  var E = monde.Essais, A = monde.Aide, L = monde.LoisRobot, C = monde.Dessins.C, teinte = monde.Dessins.teinte;
  var B = { A: ['vert', 'verte : un pas', '<path d="M24 35V13M15 22l9-9 9 9"/>'], D: ['jaune', 'jaune : tourne à droite', '<path d="M14 36V24a7 7 0 0 1 7-7h13M27 9l8 8-8 8"/>'], G: ['bleu', 'bleue : tourne à gauche', '<path d="M34 36V24a7 7 0 0 0-7-7H14M21 9l-8 8 8 8"/>'], F: ['blanc', 'blanche : fin de la répétition', '<path d="M16 13h12v22H16"/>'], C: ['orange', 'orange : si coussin devant, tourne à droite ; sinon, un pas', '<path d="M8 24s6-9 16-9 16 9 16 9-6 9-16 9-16-9-16-9z"/><circle cx="24" cy="24" r="3.500"/>'], J: ['gris', 'grise : avance jusqu’au coussin', '<path d="M8 24h20M21 16l8 8-8 8M37 12v24"/>'] };
  function genre(b) { return L.fois(b) ? ['rouge', 'rouge : répète ' + L.fois(b) + ' fois', ''] : B[b]; }
  function brique(b) { var g = genre(b), c = C[g[0]], n = L.fois(b), clair = /blanc|jaune|orange|vert|gris/.test(g[0]); return '<svg class="ordre" viewBox="0 0 48 54" aria-hidden="true"><path d="M8 3h12v7H8zM28 3h12v7H28z" fill="' + teinte(c, -0.12) + '" stroke="' + teinte(c, -0.45) + '" stroke-width="1.500"/><rect x="1.500" y="8" width="45" height="44" rx="6" fill="' + c + '" stroke="' + teinte(c, -0.45) + '" stroke-width="2"/><g transform="translate(0 6)" fill="none" stroke="' + (clair ? '#1d2440' : '#fff') + '" stroke-width="5" stroke-linecap="round" stroke-linejoin="round">' + g[2] + '</g>' + (n ? '<text x="24" y="39" text-anchor="middle" font-size="25" font-weight="800" fill="#fff">×' + n + '</text>' : '') + '</svg>'; }
  function lire(p) { return p.map(function (b) { return genre(b)[1].split(' :')[0]; }).join(', '); }
  // le grand qui joue le robot, vu de dessus : ses chaussures et ses yeux montrent où il regarde
  var ROBOT = '<svg viewBox="0 0 100 100" aria-hidden="true"><path d="M28 24q0-14 9-14t9 14v12H28zM54 24q0-14 9-14t9 14v12H54z" fill="#1d2440"/><ellipse cx="50" cy="56" rx="43" ry="23" fill="#2f7fd6" stroke="#1d2440" stroke-width="3"/><rect x="23" y="28" width="54" height="56" rx="6" fill="#d9a867" stroke="#1d2440" stroke-width="3"/><path d="M50 50v34M23 64h54" stroke="#b9843f" stroke-width="3"/><circle cx="38" cy="38" r="7" fill="#fff" stroke="#1d2440" stroke-width="2.500"/><circle cx="62" cy="38" r="7" fill="#fff" stroke="#1d2440" stroke-width="2.500"/><circle cx="38" cy="35.500" r="3" fill="#1d2440"/><circle cx="62" cy="35.500" r="3" fill="#1d2440"/><path d="M50 72v-9" stroke="#1d2440" stroke-width="3"/><circle cx="50" cy="74" r="4.500" fill="#d8352a" stroke="#1d2440" stroke-width="2"/></svg>';
  var ETOILE = '<svg viewBox="0 0 48 48" class="etoile" aria-hidden="true"><path d="M24 5l5.600 12 13 1.600-9.600 9 2.500 13L24 34.200l-11.500 6.400 2.500-13-9.600-9 13-1.600z" fill="#ffc93c" stroke="#8a5a00" stroke-width="2.500" stroke-linejoin="round"/></svg>', COUSSIN = '<svg viewBox="0 0 48 48" class="coussin" aria-hidden="true"><path d="M7 8q17 5 34 0-4 16 0 32-17-5-34 0 4-16 0-32z" fill="#8c4fc4" stroke="#4d2378" stroke-width="2.500" stroke-linejoin="round"/><circle cx="24" cy="24" r="3" fill="#4d2378"/></svg>';

  E.robot = function (X) {
    var z = document.getElementById('tapis'), ins = X.insec, niv = X.niv, h = Math.random, course = 0, monde2 = null, rangeeVue = [], angle = 0, vus = {};
    z.hidden = false; document.body.classList.add('e-tapis');
    // la phrase dite a le temps de finir avant que le robot ait fini sa liste (courir)
    var parle = 0; function dit(t, m) { parle = Date.now() + Math.min(6500, 400 + t.length * 65); X.dit(t, m || 'cherche'); }

    /* ---------- le tapis et la rangée ---------- */
    // o : { touche: f(x, y) les cases se touchent ; brique: f(i) les briques se touchent ; trace: les cases d'un chemin à refaire }
    function poser(m, p, o) {
      course++; o = o || {}; monde2 = m; rangeeVue = p; X.etat.m = m; X.etat.p = p; X.etat.occupe = false; angle = m ? m.d * 90 : 0; var c = '', x, y, mur, but, t = o.trace || [];
      if (m) for (y = 0; y < m.h; y++) for (x = 0; x < m.w; x++) {
        mur = (m.murs || []).some(function (q) { return q[0] === x && q[1] === y; }); but = m.but && m.but[0] === x && m.but[1] === y; var bal = o.touche && !mur ? 'button' : 'span';
        c += '<' + bal + (bal === 'button' ? ' type="button" aria-label="Case ' + (x + 1) + ', rang ' + (y + 1) + '"' : '') + ' class="case' + ((x + y) % 2 ? ' b' : '') + (t.indexOf(x + ',' + y) >= 0 ? ' trace' : '') + '" data-x="' + x + '" data-y="' + y + '">' + (mur ? COUSSIN : but ? ETOILE : '') + '</' + bal + '>';
      }
      z.innerHTML = (m ? '<div class="sol"><div class="carreaux" style="--w:' + m.w + ';--h:' + m.h + '" role="group" aria-label="Le tapis">' + c + (t.length ? fil(t, m) : '') + '<div class="lui" role="img" aria-label="Le robot">' + ROBOT + '</div></div></div>' : '') + '<div class="ordres' + (p.length > 9 ? ' longue' : '') + '" role="group" aria-label="La rangée de briques">' + ordres(p, o.brique) + '</div>';
      if (m) placer(m.x, m.y); [].slice.call(z.querySelectorAll('button.case')).forEach(function (b) { b.onclick = function () { o.touche(+b.dataset.x, +b.dataset.y, b); }; }); [].slice.call(z.querySelectorAll('button.br')).forEach(function (b) { b.onclick = function () { o.brique(+b.dataset.i, b); }; });
    }
    // le chemin à refaire, tracé d'un trait : les cases seules ne disent pas dans quel ordre on y passe
    function fil(t, m) { var q = t.map(function (c) { c = c.split(','); return [+c[0] * 10 + 5, +c[1] * 10 + 5]; }), n = q.length, a = q[n - 1], b = q[n - 2], dx = (a[0] - b[0]) / 10, dy = (a[1] - b[1]) / 10; return '<svg class="fil" viewBox="0 0 ' + m.w * 10 + ' ' + m.h * 10 + '" aria-hidden="true"><path d="M' + q.join('L') + 'M' + [a[0] - dx * 2.4 - dy * 2, a[1] - dy * 2.4 + dx * 2] + 'L' + [a[0] + dx, a[1] + dy] + 'L' + [a[0] - dx * 2.4 + dy * 2, a[1] - dy * 2.4 - dx * 2] + '"/></svg>'; }
    function ordres(p, touche) { var dans = false; return p.map(function (b, i) { var bal = touche ? 'button' : 'span', r = L.fois(b); if (r) dans = true; var s = '<' + bal + (touche ? ' type="button" aria-label="Brique ' + (i + 1) + ', ' + genre(b)[1] + '"' : ' role="img" aria-label="' + genre(b)[1] + '"') + ' class="br' + (dans ? ' dans' : '') + (r ? ' ouvre' : '') + (b === 'F' ? ' ferme' : '') + '" data-i="' + i + '">' + brique(b) + '</' + bal + '>'; if (b === 'F') dans = false; return s; }).join(''); }
    function lui() { return z.querySelector('.lui'); }
    function placer(x, y) { var l = lui(); if (!l || !monde2) return; l.style.left = x / monde2.w * 100 + '%'; l.style.top = y / monde2.h * 100 + '%'; l.style.width = 100 / monde2.w + '%'; l.style.height = 100 / monde2.h + '%'; l.firstChild.style.transform = 'rotate(' + angle + 'deg)'; }
    function eclairer(i) { [].slice.call(z.querySelectorAll('.br')).forEach(function (b, k) { b.classList.toggle('ici', k === i); }); }
    // le robot fait sa liste, brique après brique ; suite() à la fin, sauf si l'on est parti ailleurs
    function courir(suite, p) {
      var moi = ++course, m = monde2, l = L.jouer(m, p || rangeeVue), k = 0, d = m.d; X.etat.occupe = true; angle = m.d * 90; placer(m.x, m.y); [].slice.call(z.querySelectorAll('.pied')).forEach(function (c) { c.classList.remove('pied'); }); marquer(m.x, m.y);
      function marquer(x, y) { var c = z.querySelector('.case[data-x="' + x + '"][data-y="' + y + '"]'); if (c) c.classList.add('pied'); }
      X.apres(450, function pas() {
        if (moi !== course) return; if (k >= l.length) { eclairer(-1); return X.apres(Math.max(0, parle - Date.now()), function () { if (moi !== course) return; X.etat.occupe = false; suite(); }); } var e = l[k++]; eclairer(e.i); if (e.d !== d) { angle += (e.d - d + 4) % 4 === 1 ? 90 : -90; d = e.d; }
        placer(e.x, e.y); marquer(e.x, e.y); var r = lui(); r.classList.toggle('boum', e.boum); X.S.bruit(e.boum ? 'non' : 'pose'); X.apres(l.length > 14 ? 380 : 560, function () { r.classList.remove('boum'); pas(); });
      });
    }
    function revenir() { course++; X.etat.occupe = false; angle = monde2.d * 90; placer(monde2.x, monde2.y); eclairer(-1); }
    function boutons(l) { var act = {}; X.outils(l.map(function (b, i) { act[b[0]] = b[2]; return X.gros(b[0], b[1], i ? 1 : 0); }).join(''), act); }

    /* ---------- la carte : l'ensemble d'abord ---------- */
    var PARTS = [['devine', 'Devine', deviner, 0], ['repare', 'Répare', reparer, 0], ['court', 'Raccourcis', raccourcir, 1], ['vrai', 'En vrai, avec un grand', enVrai, 0], ['idees', 'Moteur, capteur, si…', idees, 1], ['hist', niv ? 'Trois histoires vraies' : 'Une histoire vraie', histoires, 0]];
    function carte(court) {
      X.etat.phase = 'carte'; var l = PARTS.filter(function (p) { return niv >= p[3]; }), neuf = l.filter(function (p) { return !vus[p[0]]; })[0], act = {}; poser({ w: 4, h: 3, x: 0, y: 2, d: 0, murs: [] }, niv ? ['A', 'A', 'D', 'A', 'A'] : ['A', 'D', 'A', 'A']);
      X.outils('<div class="reponses carte-robot">' + l.map(function (p) { act[p[0]] = function () { p[2](); }; return X.gros(p[0], (vus[p[0]] ? '★ ' : '') + p[1], p !== neuf); }).join('') + '</div>', act);
      dit(court ? 'Et maintenant ?' : niv ? 'Une rangée de briques, c’est une liste d’ordres. Un grand joue le robot : il fait exactement ce qui est écrit, rien de plus. Par où commences-tu ?' : 'Un grand joue le robot ! Tes briques sont ses ordres. Regarde : il les suit, une par une.', 'content'); courir(function () { /* il attend */ });
    }
    function fini(k) { vus[k] = 1; X.fini(); X.S.bruit('juste'); }

    /* ---------- 1. deviner avant de lancer ---------- */
    function deviner() {
      var k = 0, G = niv === 0 ? ['droit', 'libre', 'boum'] : ['libre', 'boum', 'libre']; tour();
      function tour() {
        var s = L.devine(niv, G[k], h), f = L.fin(s.m, s.p); X.etat.phase = 'devine'; X.etat.k = k; X.etat.bon = [f.x, f.y]; poser(s.m, s.p, { touche: parie }); X.outils('', {});
        dit(niv === 0 && k === 1 ? 'La jaune : il tourne sur place. Où va-t-il s’arrêter ? Touche la case.' : G[k] === 'boum' ? 'Un coussin est sur le tapis ! Le robot obéit quand même. Où va-t-il s’arrêter ?' : k ? 'Et avec cette rangée ? Touche la case où il va s’arrêter.' : niv === 0 ? 'La brique verte : un pas. Où va-t-il s’arrêter ? Touche la case.' : niv === 1 ? 'Verte : un pas. Jaune ou bleue : il tourne sur place, sans avancer. Où va-t-il s’arrêter ? Touche la case.' : 'Entre la rouge et la blanche, il recommence. Suis la liste des yeux, puis touche la case où il va s’arrêter.');
      }
      function parie(x, y, b) {
        if (X.etat.phase !== 'devine') return; X.etat.phase = 'regarde'; b.classList.add('pari'); var bon = x === X.etat.bon[0] && y === X.etat.bon[1], boum = G[k] === 'boum'; X.resultat(bon); X.outils('', {}); dit('On regarde…');
        courir(function () { X.etat.phase = 'vu'; X.S.bruit(bon ? 'juste' : 'non'); suite(); dit((bon ? 'Oui, pile là ! ' : 'Il s’arrête ici. ') + (boum ? 'Boum, le coussin ! Il n’a pas réfléchi : il a fait sa liste jusqu’au bout.' : bon ? 'Tu as joué la rangée dans ta tête avant lui.' : 'Suis la rangée avec ton doigt, une brique à la fois.'), bon ? 'joie' : 'cherche'); });
      }
      function suite() { var der = k === G.length - 1; if (der) fini('devine'); boutons(der ? [['repare', 'Répare une rangée', reparer], ['revoir', 'Revoir', revoir], ['carte', 'La carte', function () { carte(true); }]] : [['suite', 'Une autre', function () { k++; tour(); }], ['revoir', 'Revoir', revoir]]); }
      function revoir() { X.outils('', {}); courir(suite); }
    }

    /* ---------- 2. trouver la brique qui se trompe ---------- */
    function reparer() {
      var k = 0, s, rate; tour();
      function tour() { s = L.bug(niv, h); rate = false; X.etat.bon = s.i; X.etat.o = s.o; X.etat.k = k; montre(); }
      function montre() { X.etat.phase = 'montre'; poser(s.m, s.p); X.outils('', {}); dit(k ? 'Encore une rangée qui se trompe. Regarde bien où il quitte le bon chemin.' : 'Il devait aller sur l’étoile. Regarde, une brique se trompe !'); courir(cherche); }
      function cherche() { X.etat.phase = 'cherche'; poser(s.m, s.p, { brique: touche }); boutons([['revoir', 'Revoir', montre]]); dit('Raté ! Une seule brique se trompe. Touche-la.'); }
      function touche(i, b) {
        if (X.etat.phase !== 'cherche') return; [].slice.call(z.querySelectorAll('.br')).forEach(function (c) { c.classList.remove('choisie'); });
        if (i !== s.i) { if (!rate) X.resultat(false); rate = true; X.S.bruit('non'); b.disabled = true; return dit(s.p[i] === 'F' ? 'La blanche dit seulement où finit la répétition. Cherche une autre brique.' : 'Même en changeant celle-là, il n’arrive pas à l’étoile. Fais marcher ton doigt sur le tapis.', 'oups'); }
        X.etat.phase = 'change'; b.classList.add('choisie'); X.S.bruit('juste'); var act = {}; X.outils('<div class="reponses">' + L.autres(s.p[i], niv).map(function (o) { act['b' + o] = function (c) { essaie(o, c); }; return '<button type="button" class="gros clair" data-a="b' + o + '" aria-label="' + genre(o)[1] + '">' + brique(o) + '</button>'; }).join('') + '</div>', act); dit('C’est elle ! Quelle brique faut-il à sa place ?', 'joie');
      }
      function essaie(o, c) {
        if (o !== s.o) { if (!rate) X.resultat(false); rate = true; X.S.bruit('non'); c.disabled = true; return dit('Avec celle-là, il n’y va pas non plus. Essaie encore.', 'oups'); }
        if (!rate) X.resultat(true); var q = s.p.slice(); q[s.i] = o; X.etat.phase = 'verifie'; poser(s.m, q); X.outils('', {}); dit('On vérifie…'); courir(function () { X.etat.phase = 'vu'; if (k) { fini('repare'); boutons([niv ? ['court', 'Raccourcis une rangée', raccourcir] : ['vrai', 'En vrai, avec un grand', enVrai], ['autre', 'Encore une', function () { tour(); }], ['carte', 'La carte', function () { carte(true); }]]); } else { X.S.bruit('juste'); boutons([['suite', 'Une autre', function () { k++; tour(); }]]); } dit(k ? 'Réparé ! Une erreur dans une liste d’ordres s’appelle un bug. Tout le monde en fait, on les cherche.' : 'Réparé ! Il est sur l’étoile.', 'joie'); });
      }
    }

    /* ---------- on compose une rangée ; sert à raccourcir, et à recopier celle de la table ---------- */
    // o : { max, avec: les briques proposées, libre, mot, va(p), depart, trace, m, aide }
    function composer(o) {
      var p = (o.depart || []).slice(), ici = null; function dessine() { var m = o.m || L.tapisPour(p); poser(m, p, { trace: o.trace, brique: p.length ? ote : null }); X.etat.composee = p.slice(); palette(); }
      function ote(i) { p.splice(i, 1); X.S.bruit('roule'); dessine(); }
      function ouverte() { var n = 0; p.forEach(function (b) { if (L.fois(b)) n++; else if (b === 'F') n--; }); return n > 0; }
      function palette() {
        var act = {}, l = o.avec.map(function (b) { var bl = b === 'F' ? ouverte() : L.fois(b) ? !ouverte() : true; act['b' + b.charAt(0)] = function () { if (p.length >= o.max) { dit('La rangée est pleine. Touche une brique pour l’enlever.', 'oups'); return; } p.push(b); dessine(); }; return '<button type="button" class="gros clair pose" data-a="b' + b.charAt(0) + '" aria-label="Ajouter la ' + genre(b)[1] + '"' + (bl ? '' : ' disabled') + '>' + brique(b) + '</button>'; }).join(''), k = p.map(L.fois).reduce(function (a, n, i) { return n ? i : a; }, -1);
        if (k >= 0) { act.moins = function () { p[k] = 'R' + Math.max(2, L.fois(p[k]) - 1); dessine(); }; act.plus = function () { p[k] = 'R' + Math.min(9, L.fois(p[k]) + 1); dessine(); }; }
        act.va = function () { if (!L.valide(p)) { X.S.bruit('non'); return dit(ouverte() ? 'Il manque la brique blanche : où finit la répétition ?' : 'Mets au moins une brique entre la rouge et la blanche.', 'oups'); } ici = p.slice(); poser(o.m || L.tapisPour(p), p, { trace: o.trace }); X.outils('', {}); courir(function () { o.va(ici, dessine); }); }; act.aide = o.aide || function () { /* sans aide */ };
        X.outils('<div class="reponses briques-a-poser">' + l + '</div>' + (k >= 0 ? '<div class="combien"><button type="button" class="rond" data-a="moins" aria-label="Une fois de moins">' + X.ic('moins') + '</button><b>' + L.fois(p[k]) + ' fois</b><button type="button" class="rond" data-a="plus" aria-label="Une fois de plus">' + X.ic('plus') + '</button></div>' : '') + '<button type="button" class="gros" data-a="va"' + (p.length ? '' : ' disabled') + '>' + (o.mot || 'Vas-y, robot !') + '</button>' + (o.aide ? X.gros('aide', 'Un indice', 1) : ''), act);
      }
      dessine();
    }

    /* ---------- 3. le même chemin, avec moins de briques ---------- */
    function raccourcir() {
      var l = niv === 1 ? ['escalier', 'carre'] : ['carre', 'marches', 'creneau'], k = 0, rate; tour();
      function tour() { var c = L.COURTS[l[k]]; rate = false; X.etat.phase = 'long'; X.etat.court = l[k]; poser(c.m, c.p, { trace: L.cases(c.m, c.p) }); X.outils('', {}); dit(c.dit + ' Cela fait ' + c.p.length + ' briques. C’est beaucoup !'); courir(function () { boutons([['go', 'Je raccourcis !', atelier], ['revoir', 'Revoir', tour]]); }); }
      function atelier() {
        var c = L.COURTS[l[k]], T = L.cases(c.m, c.p); X.etat.phase = 'compose'; composer({ m: c.m, trace: T, max: 14, avec: ['A', 'D', 'G', 'R3', 'F'], aide: function () { dit(c.presque ? 'Fais comme s’il finissait bien rond : ajoute ce qui manque à la fin. Le morceau qui se répète a alors ' + c.motif + ' briques.' : 'Le morceau qui se répète a ' + c.motif + ' briques : ' + lire(c.p.slice(0, c.motif)) + '.'); }, va: function (p, encore) {
          var q = L.cases(c.m, p).join('|') === T.join('|'); if (!q) { if (!rate) X.resultat(false); rate = true; X.S.bruit('non'); encore(); X.etat.phase = 'compose'; return dit('Ce n’est pas le même chemin. Suis le trait, puis change une brique.', 'oups'); }
          if (p.length > c.mini) { encore(); X.S.bruit('pose'); return dit(p.length >= c.p.length ? 'C’est le bon chemin, mais pas plus court. Rouge, le morceau, blanche : essaie.' : 'Le bon chemin, avec ' + p.length + ' briques. On peut faire encore plus court !', 'content'); }
          if (!rate) X.resultat(true); X.etat.phase = 'vu'; var der = k === l.length - 1; if (der) fini('court'); else X.S.bruit('juste');
          boutons(der ? [['vrai', 'En vrai, avec un grand', enVrai], ['carte', 'La carte', function () { carte(true); }]] : [['suite', 'Un autre chemin', function () { k++; tour(); }]]);
          dit(c.p.length + ' briques, et maintenant ' + p.length + ' ! ' + (c.presque ? 'Un petit tour de trop, et tout devient régulier. Comme 9 fois 8 : on fait 10 fois 8, puis on enlève 8.' : 'Tu as vu ce qui se répète : impossible de faire plus court, toutes les rangées ont été essayées.'), 'joie');
        } }); dit(c.presque ? 'Suis le trait. Et si on lui faisait faire un petit tour de plus à la fin ?' : 'Refais ce chemin. Rouge : répète. Blanche : fin de ce qui se répète.');
      }
    }

    /* ---------- 4. en vrai : un grand obéit, puis l'écran joue la même rangée ---------- */
    var d = { cle: 'robot', nom: 'Le robot, c’est un grand', lots: niv ? [['b22', 'vert', 6], ['b22', 'jaune', 3], ['b22', 'bleu', 3]].concat(niv === 2 ? [['b24', 'rouge', 1], ['b24', 'blanc', 1]] : []) : [['b22', 'vert', 5], ['b22', 'jaune', 3]],
      quoi: 'Un adulte joue le robot et suit exactement une rangée de briques de couleur. Puis l’écran joue la même rangée, et l’enfant compare.', prends: 'Appelle un grand : c’est lui, le robot. ' + (niv === 2 ? 'Rouge et blanche : répète. Sur la rouge, autant de petites briques que de fois.' : 'Prenez ces briques. D’autres couleurs vont aussi : dites ce que chacune veut dire.'), garde: 'Avec un grand, loin des escaliers. Devant un meuble : « boum », il ne bouge plus.', sans: 'Des papiers de couleur, avec une flèche.',
      pas: [{ t: 'Le robot se met au bord du tapis. Pose un doudou plus loin : c’est là qu’il doit aller.' }, { t: 'Pose ta rangée de briques, de gauche à droite. ' + (niv ? 'Verte, un pas. Jaune, à droite. Bleue, à gauche.' : 'Verte, un pas. Jaune, il tourne.') }, { t: 'Avant qu’il parte, devine ! Pose un coussin là où il va s’arrêter.' }, { t: 'Le robot lit les briques une par une. Il fait exactement ce qu’elles disent, même si c’est bête !', h: 'joie' }, { t: 'Pas sur le doudou ? Change une seule brique, et recommence. Garde ta dernière rangée sur la table.' }].map(function (p, i) { p.f = function () { var l = niv ? ['A', 'A', 'G', 'A', 'A'] : ['A', 'D', 'A', 'A'], m = { w: 4, h: 4, x: niv ? 2 : 0, y: 3, d: 0, murs: [], but: niv ? [0, 1] : [2, 2] }; if (!i) l = []; poser(m, l); if (i === 3) courir(function () { /* il est arrivé */ }); }; return p; }),
      scene: function () { poser({ w: 4, h: 3, x: 0, y: 2, d: 1, murs: [], but: [3, 1] }, niv ? ['A', 'D', 'G'].concat(niv === 2 ? ['R3', 'A', 'F'] : []) : ['A', 'D']); }, mesure: recopier, suites: [['La carte', function () { carte(true); }]] };
    function recopier(finir) {
      X.etat.phase = 'recopie'; composer({ max: 12, avec: niv ? niv === 2 ? ['A', 'D', 'G', 'R3', 'F'] : ['A', 'D', 'G'] : ['A', 'D'], va: function (p, encore) {
        X.etat.phase = 'compare'; X.S.bruit('juste'); A.choix(X, 'Et ton robot du tapis, il s’est arrêté au même endroit ?', [{ t: 'Oui, pareil', v: 0 }, { t: 'Presque', v: 1 }, { t: 'Pas du tout', v: 2 }, { t: 'Je corrige ma rangée', v: 3 }], function (v) {
          if (v === 3) { X.etat.phase = 'recopie'; encore(); return dit('Touche une brique pour l’enlever, puis ajoute la bonne.'); }
          finir(v + 1, ['Deux robots, une même rangée, un même chemin : une liste claire marche partout. Échangez les rôles !', 'Des pas plus petits, un virage pas tout à fait droit ? Un vrai robot aussi se trompe un peu, à cause du sol et des roues.', 'Relisez la rangée ensemble, brique par brique. Il a peut-être réfléchi à ta place, et un robot n’a pas le droit !'][v]);
        });
      } }); dit('Recopie ici ta rangée de la table, dans le même ordre. Le robot de l’écran va la jouer.');
    }
    function enVrai() { A.table(X, d); }

    /* ---------- 5. les idées de tous les robots, à refaire avec ce que l'on a ---------- */
    // deux roues vues de dessus ; g et v : leur vitesse
    function roues(g, v) { function r(x, s) { return '<rect x="' + (x - 13) + '" y="52" width="26" height="66" rx="8" fill="#2f3440"/><path d="M' + (x - 13) + ' 68h26M' + (x - 13) + ' 85h26M' + (x - 13) + ' 102h26" stroke="#6b7280" stroke-width="4"/>' + (s ? '<path d="M' + (x + (x < 100 ? -30 : 30)) + ' ' + (s > 0 ? '112V60m-11 12 11-13 11 13' : '58v52m-11-12 11 13 11-13') + '" fill="none" stroke="#1c7c43" stroke-width="8" stroke-linecap="round" stroke-linejoin="round"/>' : '<path d="M' + (x + (x < 100 ? -40 : 20)) + ' 75h20v20h-20z" fill="#c23a2c"/>'); } return '<svg class="roues" viewBox="0 0 200 160" role="img" aria-label="Un robot à deux roues, vu de dessus : à gauche, la roue ' + ['recule', 'est arrêtée', 'avance'][g + 1] + ' ; à droite, elle ' + ['recule', 'est arrêtée', 'avance'][v + 1] + '"><rect x="62" y="38" width="76" height="92" rx="14" fill="#f6bd16" stroke="#8a5a00" stroke-width="4"/><circle cx="84" cy="56" r="8" fill="#fff" stroke="#1d2440" stroke-width="3"/><circle cx="116" cy="56" r="8" fill="#fff" stroke="#1d2440" stroke-width="3"/>' + r(52, g) + r(148, v) + '</svg>'; }
    function image(svg) { course++; X.etat.occupe = false; z.innerHTML = '<div class="image">' + svg + '</div>'; }
    var IDEES = [
      { i: 'moteur', n: 'Le moteur', joue: function (suite) {
        image(roues(1, 0)); A.demander(X, 'Deux moteurs, un par roue. Le gauche tourne, le droit est arrêté. Où va ce robot ?', rep(L.moteurs(1, 0), { devant: ['Tout droit', 'Pour aller droit, les deux roues doivent avancer pareil.'], droite: ['Il tourne à droite', ''], gauche: ['Il tourne à gauche', 'C’est la roue gauche qui avance : elle pousse son côté devant, et le robot part de l’autre.'] }), function () {
          image(roues(1, -1)); A.demander(X, 'Oui ! Et si une roue avance pendant que l’autre recule, à la même vitesse ?', rep(L.moteurs(1, -1), { place: ['Il tourne sur place', ''], devant: ['Il avance', 'Une roue le pousse devant, l’autre derrière : il ne va nulle part, mais il pivote.'], rien: ['Il ne bouge pas', 'Les deux roues tournent ! Imagine tes deux pieds : un devant, un derrière.'] }), function () { suite('Il pivote sur place, comme un char ou un robot aspirateur.'); }); }); },
        defi: 'Avec tes moteurs : fais tourner ta machine sur place, puis en grand rond. Sans moteur : n’avance que le pied gauche. De quel côté pars-tu ?', quoi: 'Chercher comment deux roues font tourner un robot, avec des moteurs ou avec ses pieds.' },
      { i: 'capteur', n: 'Le capteur', joue: function (suite) {
        var m = { w: 5, h: 3, x: 0, y: 1, d: 1, murs: [[4, 1]] }, n = { w: 5, h: 3, x: 0, y: 1, d: 1, murs: [[2, 1]] }; poser(m, ['A', 'A', 'A']); X.etat.phase = 'montre'; X.outils('', {}); dit('Trois pas, et il s’arrête juste devant le coussin.'); courir(function () { poser(n, []); A.demander(X, 'Je déplace le coussin. Quelle brique va le faire s’arrêter juste devant, où que soit le coussin ?', [['Trois vertes', 'Trois pas, c’est toujours trois pas : il ne voit rien, et il se cogne.'], ['Une grise : avance jusqu’au coussin', '']], function () { poser(n, ['J']); X.outils('', {}); X.etat.phase = 'verifie'; dit('On vérifie…'); courir(function () { suite('Il regarde devant lui à chaque pas. Un capteur, c’est un œil, une oreille ou un doigt pour la machine.'); }); }); }); },
        defi: 'Avec un capteur : fais-la s’arrêter devant un livre, puis déplace le livre. Sans capteur : ferme les yeux, une main devant, un grand à côté. Ta main est le capteur !', quoi: 'Faire s’arrêter une machine, ou soi-même les yeux fermés avec un adulte, devant un obstacle que l’on déplace.' },
      { i: 'si', n: 'Si… alors', joue: function (suite) {
        var s = niv === 2 ? { m: { w: 5, h: 4, x: 0, y: 0, d: 1, murs: [[3, 0], [2, 3]] }, p: ['R7', 'C', 'F'] } : { m: { w: 4, h: 3, x: 0, y: 0, d: 1, murs: [[3, 0]] }, p: ['R5', 'C', 'F'] }, f = L.fin(s.m, s.p); X.etat.phase = 'devine'; X.etat.bon = [f.x, f.y]; X.outils('', {}); poser(s.m, s.p, { touche: function (x, y, b) { if (X.etat.phase !== 'devine') return; X.etat.phase = 'regarde'; b.classList.add('pari'); var bon = x === f.x && y === f.y; X.resultat(bon); dit('On regarde…'); courir(function () { suite((bon ? 'Oui ! ' : 'Il s’arrête ici. ') + 'Une seule brique orange, et il contourne le coussin tout seul. La même marcherait avec le coussin ailleurs.'); }); } });
        dit('Orange : si un coussin est devant, alors il tourne à droite, sinon il fait un pas. Il recommence ' + L.fois(s.p[0]) + ' fois. Où s’arrête-t-il ? Touche la case.'); },
        defi: 'Avec un capteur : si elle voit un obstacle, alors elle tourne, sinon elle avance. Sans rien : si je tape dans mes mains, alors le robot s’assied, sinon il marche. Inventez la vôtre !', quoi: 'Inventer une règle « si… alors, sinon » et la faire suivre par une machine ou par quelqu’un.' },
      { i: 'repete', n: 'Répéter', joue: function (suite) {
        var m = { w: 4, h: 4, x: 0, y: 3, d: 0, murs: [] }, p = ['R4', 'A', 'A', 'D', 'F'], f = L.fin(m, p); X.etat.phase = 'devine'; X.etat.bon = [f.x, f.y]; X.outils('', {}); poser(m, p, { touche: function (x, y, b) { if (X.etat.phase !== 'devine') return; X.etat.phase = 'regarde'; b.classList.add('pari'); var bon = x === f.x && y === f.y; X.resultat(bon); dit('On regarde…'); courir(function () { suite((bon ? 'Oui ! ' : 'Regarde : ') + 'un carré, et il revient d’où il est parti. Quatre quarts de tour font un tour complet.'); }); } });
        dit('Quatre fois : deux pas, puis un quart de tour. Où s’arrête-t-il ? Touche la case.'); },
        defi: niv === 2 ? 'Fais dessiner un carré à ta machine, ou à un grand sur le tapis. Et un triangle ? Un tour fait 360 degrés, partagés en trois virages : 120 degrés à chaque coin.' : 'Fais dessiner un carré à ta machine, ou à un grand sur le tapis, avec le moins d’ordres possible. Et un rectangle ?', quoi: 'Dessiner un carré avec un ordre répété, sur le tapis ou avec une machine.' }
    ];
    function rep(bon, o) { return Object.keys(o).map(function (k) { return [o[k][0], k === bon ? '' : o[k][1]]; }); }
    function idees() {
      X.etat.phase = 'idees'; course++; poser({ w: 5, h: 3, x: 0, y: 1, d: 1, murs: [[4, 1]] }, ['J', 'C', 'R4', 'A', 'F']); var act = {}, neuf = IDEES.filter(function (o) { return !vus[o.i]; })[0]; X.outils('<div class="reponses carte-robot">' + IDEES.map(function (o) { act[o.i] = function () { o.joue(function (t) { apprise(o, t); }); }; return X.gros(o.i, (vus[o.i] ? '★ ' : '') + o.n, o !== neuf); }).join('') + X.gros('carte', 'La carte', 1) + '</div>', Object.assign(act, { carte: function () { carte(true); } })); dit('Quatre idées, les mêmes dans toutes les machines à programmer : un moteur bouge, un capteur sent, « si… alors » choisit, « répète » recommence.', 'content');
    }
    function apprise(o, t) { X.etat.phase = 'appris'; fini(o.i); if (IDEES.every(function (q) { return vus[q.i]; })) vus.idees = 1; boutons([['defi', 'Le défi en vrai', function () { defi(o); }], ['idees', 'Une autre idée', idees]]); dit(t, 'joie'); }
    function defi(o) { X.etat.phase = 'defi'; X.outils('<p class="sans garde">' + ins('À faire avec un grand, avec ce que tu as à la maison.') + '</p>' + X.gros('fait', 'Je l’ai fait !') + X.gros('idees', 'Plus tard', 1), { idees: idees, fait: function () { var ok = X.declarer('robot-' + o.i, o.n, o.quoi, 0); X.etat.phase = 'defi-fait'; X.S.bruit('juste'); boutons([['idees', 'Une autre idée', idees], ['carte', 'La carte', function () { carte(true); }]]); dit('Bravo ! Qu’est-ce qui t’a surpris ? Raconte-le.' + (ok ? ' Quand un parent dira oui, tu auras tes points.' : ''), 'joie'); } }); dit(o.defi, 'cherche'); }

    /* ---------- 6. trois histoires vraies qui se suivent ---------- */
    function carton(n, decal) { var t = '', i, j; for (i = 0; i < 4; i++) for (j = 0; j < 9; j++) if ((i * 5 + j * 3 + n * 7 + i * j) % 4 < 2) t += '<circle cx="' + (20 + j * 15) + '" cy="' + (12 + i * 11 + decal) + '" r="4" fill="#6b4a1e"/>'; return '<rect x="6" y="' + decal + '" width="148" height="50" rx="4" fill="#ecd2a0" stroke="#8a5a2b" stroke-width="2.500"/>' + t; }
    var CARTES = '<svg viewBox="0 0 330 180" role="img" aria-label="Des cartes à trous reliées, et des fils levés là où il y a un trou">' + [0, 1, 2].map(function (i) { return carton(i, 8 + i * 58); }).join('') + '<path d="M30 58v8M130 58v8M30 116v8M130 116v8" stroke="#8a5a2b" stroke-width="3"/>' + [1, 0, 1, 1, 0, 0, 1, 0].map(function (v, i) { var x = 185 + i * 18; return '<path d="M' + x + ' 170V' + (v ? 52 : 104) + '" stroke="' + (v ? '#d8352a' : '#1f62c4') + '" stroke-width="6" stroke-linecap="round"/><circle cx="' + x + '" cy="26" r="7" fill="' + (v ? '#6b4a1e' : 'none') + '" stroke="#6b4a1e" stroke-width="2"/>'; }).join('') + '</svg>';
    var ADA = '<svg viewBox="0 0 330 180" role="img" aria-label="Une page de notes et des roues dentées">' + '<path d="M30 14h120v152H30z" fill="#fffaf0" stroke="#8a5a2b" stroke-width="3"/>' + [0, 1, 2, 3, 4, 5, 6].map(function (i) { return '<path d="M44 ' + (38 + i * 18) + 'h' + [90, 74, 86, 60, 90, 80, 48][i] + '" stroke="#5a6480" stroke-width="4" stroke-linecap="round"/>'; }).join('') + [[215, 66, 40], [272, 118, 34]].map(function (r) { var t = ''; for (var i = 0; i < 12; i++) t += '<rect x="' + (r[0] - 5) + '" y="' + (r[1] - r[2] - 8) + '" width="10" height="14" fill="#b9843f" transform="rotate(' + i * 30 + ' ' + r[0] + ' ' + r[1] + ')"/>'; return t + '<circle cx="' + r[0] + '" cy="' + r[1] + '" r="' + r[2] + '" fill="#d9a867" stroke="#8a5a2b" stroke-width="3"/><circle cx="' + r[0] + '" cy="' + r[1] + '" r="9" fill="#8a5a2b"/>'; }).join('') + '</svg>';
    var PAPILLON = '<svg viewBox="0 0 330 180" role="img" aria-label="Un papillon de nuit collé dans un cahier">' + '<path d="M30 10h270v160H30z" fill="#fffaf0" stroke="#8a5a2b" stroke-width="3"/><path d="M46 40h238M46 66h238M46 92h238M46 118h238M46 144h238" stroke="#b8c7dd" stroke-width="2"/><g transform="translate(165 88)" stroke="#4a3520" stroke-width="2.500"><path d="M0-6C-20-40-62-34-64-14c-1 16 34 24 64 16zM0-6c20-34 62-28 64-8 1 16-34 24-64 16z" fill="#a98a63"/><path d="M0 2c-22 6-40 18-32 32 8 10 28-8 32-24zM0 2c22 6 40 18 32 32-8 10-28-8-32-24z" fill="#c4a67e"/><ellipse cy="6" rx="6" ry="24" fill="#6b4a2e"/><path d="M-3-16q-8-14-18-16M3-16q8-14 18-16" fill="none"/></g><path d="M120 74h90v28h-90z" fill="#fff" fill-opacity=".55" stroke="#c9bfa6" stroke-width="1.500"/></svg>';
    function histoires() {
      vus.hist = 0; image(CARTES);
      if (niv === 0) return A.demander(X, 'Une machine tisse des fleurs sur un tissu. Qui lui dit quel fil lever ?', [['Un oiseau', 'Non, mais ce serait joli ! Regarde le dessin : il y a des trous.'], ['Des cartes à trous', '']], function () { A.marche(X, [{ t: 'Un trou : le fil monte. Pas de trou : il reste en bas. Une carte après l’autre, comme tes briques !', h: 'joie' }, { t: 'Bien plus tard, une grande machine à calculer s’est arrêtée. Un papillon de nuit était coincé dedans ! On l’a collé dans un cahier.', f: function () { image(PAPILLON); } }], clore, 'Et moi ?'); });
      A.demander(X, 'Il y a deux cents ans, à Lyon, un métier tisse des fleurs dans la soie. Qui lui dit quels fils lever ?', [['Un moteur électrique', 'Il n’y en avait pas encore dans les ateliers. Et un moteur donne de la force, pas des ordres.'], ['Des cartes à trous', ''], ['Une musique', 'Jolie idée ! Mais regarde le dessin : il y a des trous.']], function () {
        A.marche(X, [{ t: 'C’est le métier de Jacquard. Un trou : le fil monte. Pas de trou : il reste en bas. Une carte par rang, dans l’ordre, comme tes briques.', h: 'joie' }, { t: 'Son portrait a été tissé ainsi, avec environ 24 000 cartes ! On raconte que des visiteurs le prenaient pour une gravure.' }], ada, 'Et après ?');
      });
    }
    function ada() {
      image(ADA); A.demander(X, 'Des trous qui donnent des ordres… Qu’a-t-on voulu en faire ensuite ?', [['Une machine à calculer', ''], ['Une machine à voler', 'Pas celle-là. Pense aux nombres !'], ['Un réveil', 'Un réveil ne fait qu’une chose. Des cartes peuvent changer, et la machine change de travail.']], function () {
        A.marche(X, [{ t: 'Charles Babbage dessine cette machine. En 1843, Ada Lovelace écrit qu’elle tisserait des calculs, « comme le métier de Jacquard tisse des fleurs et des feuilles ».', h: 'joie' }, { t: 'La machine n’a jamais été finie. Ada a quand même écrit sa liste d’ordres. On dit souvent que c’est le premier programme ; des historiens en discutent encore.' }], papillon, 'Et après ?');
      });
    }
    function papillon() {
      image(PAPILLON.replace(/<g transform[\s\S]*<\/g>/, '<text x="165" y="112" text-anchor="middle" font-size="70" font-weight="800" fill="#8a5a2b">?</text>').replace('Un papillon de nuit collé dans un cahier', 'Un cahier, avec quelque chose collé dedans')); A.demander(X, 'Cent ans après, une vraie machine suit des ordres, à Harvard. Le 9 septembre 1947, elle a une panne. Que trouve l’équipe dedans ?', [['Un papillon de nuit', ''], ['Une brique', 'Pas cette fois ! C’est petit, et cela vole.'], ['De l’eau', 'Non. C’est petit, et cela vole.']], function () {
        image(PAPILLON); A.marche(X, [{ t: 'Collé dans le cahier, avec ces mots : « premier vrai cas de bug trouvé ». En anglais, bug veut dire insecte, et on le disait déjà pour une panne. C’est une blague !', h: 'joie' }, { t: 'On raconte que Grace Hopper l’a trouvé elle-même. Elle était de l’équipe, mais le musée qui garde ce cahier pense qu’il n’était sans doute pas à elle.' }], clore, 'Et moi ?');
      });
    }
    function clore() { X.etat.phase = 'conte'; fini('hist'); boutons([['repare', 'Je répare un bug', reparer], ['carte', 'La carte', function () { carte(true); }]]); dit(niv ? 'Des trous, puis une liste d’ordres, puis un bug : ta rangée de briques a les trois. À toi de chercher l’erreur !' : 'Voilà pourquoi une erreur s’appelle un bug : en anglais, cela veut dire insecte. Tu en cherches un ?', 'joie'); }

    if (X.memo) { d.scene(); return A.reprendre(X, d); } carte(false);
  };
  E.robot.court = 'pose des briques de couleur, chacune est un ordre, et un grand les suit exactement sur le tapis.'; E.robot.plat = true;
  // ce que disent les écrans fixes, rejoué par l'autre robot d'outils/preuves-robot.js
  E.robot.preuves = function (ok, R) {
    function f(m, p) { return R.marche(m, p); }
    ok(f({ w: 5, h: 3, x: 0, y: 1, d: 1, murs: [[4, 1]] }, ['A', 'A', 'A']).z.join() === '3,1', 'capteur : trois pas, juste devant'); ok(f({ w: 5, h: 3, x: 0, y: 1, d: 1, murs: [[2, 1]] }, ['A', 'A', 'A']).chocs === 2, 'capteur : trois vertes se cognent'); [1, 2, 3, 4].forEach(function (x) { ok(f({ w: 5, h: 3, x: 0, y: 1, d: 1, murs: [[x, 1]] }, ['J']).z.join() === (x - 1) + ',1', 'capteur : la grise marche partout'); });
    ok(f({ w: 4, h: 4, x: 0, y: 3, d: 0 }, ['R4', 'A', 'A', 'D', 'F']).z.join() === '0,3', 'le carré revient au départ'); ok(f({ w: 4, h: 3, x: 0, y: 0, d: 1, murs: [[3, 0]] }, ['R5', 'C', 'F']).z.join() === '2,2', 'si… alors, le petit'); ok(f({ w: 4, h: 4, x: 0, y: 3, d: 0 }, ['A', 'D', 'A', 'A']).z.join() === '2,2' && f({ w: 4, h: 4, x: 2, y: 3, d: 0 }, ['A', 'A', 'G', 'A', 'A']).z.join() === '0,1', 'les rangées montrées pour la vraie table arrivent sur l’étoile'); ok(f({ w: 5, h: 4, x: 0, y: 0, d: 1, murs: [[3, 0], [2, 3]] }, ['R7', 'C', 'F']).z.join() === '1,2', 'si… alors, le grand');
  };
})(typeof window === 'undefined' ? global : window);
