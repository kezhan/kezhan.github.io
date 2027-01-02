// The puzzle garden, the new kinds of puzzle of the school steps (K52): what the child sees and moves. The makers and solvers are
// in annees.js. Same contract as casse-tetes.js: each returns { p, consigne, indice(), detruire() } ; « bilan »: what to remember, said at the end.
window.CasseTetesAnnees = function (ctx, types) {
  'use strict';
  var L = ctx.L, D = ctx.D, A = L.annees, el = ctx.el, son = ctx.son, o = types.outils, bouton = o.bouton, jeton = o.jeton, maj = o.maj, secoue = o.secoue, hasard = Math.random;
  function tendre() { return ctx.age() === '4'; }
  function fois(n, mot) { return n + ' ' + mot + (n > 1 ? 's' : ''); }
  // a mistake that explains and lets the child go on with the same puzzle
  function dis(texte) { ctx.faute(texte, { suite: true }); }
  function grand(nom, html, label, f) { var b = bouton('action ' + nom, html, label); b.addEventListener('click', function () { son.reveil(); f(); }); return b; }
  function place(svg, x, y, t, plus) { return svg.replace('<svg ', '<svg x="' + x + '" y="' + y + '" width="' + t + '" height="' + t + '" ' + (plus || '')); }
  var COCHE = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 13l5 5 9-11" fill="none" stroke="currentColor" stroke-width="4" stroke-linecap="round" stroke-linejoin="round"/></svg>';

  // =====================================================================================================
  // GARLANDS: thread the next beads, find the wrong one, or make the same pattern with flowers
  // =====================================================================================================
  types.collier = function (niv, reglage, manche) {
    var p = L.creer(niv, manche, hasard), len = p.suite.length, modele = [], file = [], choisies = {}, vide = -1, racine = el('div', 'collier' + (p.mode === 'traduire' ? ' double' : ''));
    function nom(k) { var x = p.perles[k]; return o.nomPiece(x.f, x.c); }
    function dessin(k) { var x = p.perles[k]; return D.forme(x.f, x.c); }
    function rang(l) { var r = el('div', 'suite fil'); l.forEach(function (d, i) { d.style.setProperty('--i', i); r.appendChild(d); }); racine.appendChild(r); return r; }
    var i, rangs = [];
    if (p.mode === 'traduire') { for (i = 0; i < len; i++) modele.push(el('span', 'dalle', dessin(p.suite[i]))); rangs.push(rang(modele)); }
    for (i = 0; i < len; i++) {
      var d = bouton('dalle'); d.dataset.i = i;
      if (p.mode === 'erreur') { d.innerHTML = dessin(p.vu[i]); d.classList.add('cible'); d.setAttribute('aria-label', maj(nom(p.vu[i]))); }
      else if (p.mode === 'suite' && i < p.trou) { d.innerHTML = dessin(p.suite[i]); d.disabled = true; d.setAttribute('aria-label', maj(nom(p.suite[i]))); }
      else { d.classList.add('trou'); d.disabled = true; d.setAttribute('aria-label', 'Place vide'); }
      file.push(d);
    }
    rangs.push(rang(file)); ctx.zone.appendChild(racine);
    vide = p.mode === 'suite' ? p.trou : p.mode === 'traduire' ? 0 : -1;
    (p.fleurs || p.perles).forEach(function (x, k) { var b = p.fleurs ? jeton(x, 'button', 'piece') : bouton('piece dalle', dessin(k)); b.type = 'button'; b.dataset.i = k; b.setAttribute('aria-label', p.fleurs ? maj(D.info(x).le) : maj(nom(k))); ctx.pieces.appendChild(b); });
    if (p.mode === 'erreur') ctx.pieces.classList.add('attend');
    ctx.mesure(function (W, H) {
      var par = (W - 30) / len >= 58 ? len : Math.ceil(len / 2), lignes = Math.ceil(len / par) * rangs.length; racine.style.setProperty('--par', par); racine.classList.toggle('plie', par < len);
      return { cols: par, rows: lignes * 1.15, mx: 30 + par * 8, my: 20 + lignes * 14 + (rangs.length > 1 ? 30 : 0), max: 112, pmax: tendre() ? 96 : 84 };
    });
    marque();
    function marque() { file.forEach(function (d, i) { d.classList.toggle('ici', i === vide); }); }
    function motif() { return p.motif.map(nom).join(', '); }
    function enfile(k) { var d = file[vide]; d.innerHTML = p.fleurs ? D.fleur(p.fleurs[k]) : dessin(k); d.setAttribute('aria-label', p.fleurs ? maj(D.info(p.fleurs[k]).le) : maj(nom(k))); d.classList.remove('trou'); d.classList.add('pose'); son.pose(); }
    function pareils(i) { return file.filter(function (d, j) { return j !== i && (p.mode === 'erreur' || j < p.trou) && (j - i) % p.motif.length === 0; }); }
    function poser(piece) {
      var k = +piece.dataset.i; if (vide < 0) { dis('Touche d’abord la perle qui n’est pas à sa place.'); return; }
      if (p.mode === 'traduire') {
        var t = p.suite[vide], deja = Object.keys(choisies).filter(function (x) { return choisies[x] === k; })[0];
        if (choisies[t] === undefined && deja === undefined) choisies[t] = k;
        if (choisies[t] !== k) {
          ctx.montre(modele[vide], 'montre-c'); secoue(piece);
          dis(choisies[t] !== undefined ? 'En haut, c’est ' + nom(t) + '. Tu as déjà changé cette perle en fleur : c’est ' + D.info(p.fleurs[choisies[t]]).le + '.' : 'En haut, c’est ' + nom(t) + ' : ce n’est plus la même perle. Il faut une autre fleur.'); return;
        }
        enfile(k); vide++; if (vide >= len) { vide = -1; marque(); ctx.gagne(); } else marque(); return;
      }
      if (k !== p.suite[vide]) { ctx.montre(pareils(vide), 'montre-u'); ctx.montre(file[vide], 'montre-c'); secoue(piece); dis('Écoute le motif : ' + motif() + ', et on recommence. Ici, il faut ' + nom(p.suite[vide]) + '.'); return; }
      enfile(k); vide = p.mode === 'suite' && vide < len - 1 ? vide + 1 : -1; marque(); if (vide < 0) ctx.gagne();
    }
    function indice() {
      if (p.mode === 'traduire') { var t = p.suite[vide]; ctx.montre(modele[vide], 'montre-c'); ctx.note(choisies[t] === undefined ? 'En haut, c’est ' + nom(t) + '. Choisis une fleur pour cette perle : ce sera toujours la même.' : 'En haut, c’est ' + nom(t) + '. Quelle fleur as-tu mise la dernière fois ?'); return; }
      var i = vide >= 0 ? vide : p.faux; ctx.montre(pareils(i), 'montre-u'); if (vide >= 0) ctx.montre(file[i], 'montre-c');
      ctx.note(vide >= 0 ? 'Dis le motif tout haut : ' + motif() + ', et on recommence. Quelle perle vient ici ?' : 'Dis le motif tout haut depuis le début : ' + motif() + ', et on recommence. À quel moment ça ne va plus ?');
    }
    ctx.poseur({ direct: true, poser: poser, toucher: function (c) {
      var i = +c.dataset.i; if (p.mode !== 'erreur' || vide >= 0) return true;
      if (i !== p.faux) { ctx.montre(pareils(i), 'montre-u'); secoue(c); dis('Cette perle est bien à sa place. Dis le motif : ' + motif() + ', et on recommence.'); return true; }
      vide = i; c.innerHTML = ''; c.classList.add('trou'); c.setAttribute('aria-label', 'Place vide'); ctx.pieces.classList.remove('attend'); marque(); son.ote(); ctx.bulle('Oui, c’est elle ! Quelle perle faut-il à sa place ?', 'bravo'); return true;
    } });
    return { p: p, indice: indice, detruire: function () { ctx.pieces.classList.remove('attend'); },
      consigne: p.mode === 'suite' ? 'Regarde la guirlande : c’est toujours pareil qui revient. Continue-la !' : p.mode === 'erreur' ? 'Une perle s’est trompée de place. Touche-la !' : 'Refais le même collier en dessous, avec des fleurs : une fleur pour chaque sorte de perle.',
      bilan: p.mode === 'suite' ? 'Dans une guirlande, le même petit bout revient toujours.' : p.mode === 'erreur' ? 'Quand on connaît le motif, on entend tout de suite l’erreur.' : 'Avec d’autres images, c’est encore le même motif.' };
  };

  // =====================================================================================================
  // HOOPS: what follows the rule goes inside
  // =====================================================================================================
  function mot(cr) { var m = cr.k === 'f' ? D.FORMES[cr.v].nom : cr.k === 'c' ? D.COULEURS[cr.v].nom : cr.v ? 'grand' : 'petit'; return cr.non ? 'pas ' + m : m; }
  function estIl(cr, x) { var oui = x[cr.k] === cr.v; return 'Cette pièce ' + (oui ? 'est ' : 'n’est pas ') + (cr.k === 'f' ? D.FORMES[cr.v].un : cr.k === 'c' ? D.COULEURS[cr.v].f : cr.v ? 'grande' : 'petite'); }
  function tousLes(cr) { if (cr.non) return cr.k === 'f' ? 'tout ce qui n’est pas ' + D.FORMES[cr.v].un : 'tout ce qui n’est pas ' + D.COULEURS[cr.v].nom; return cr.k === 'f' ? (cr.v === 3 ? 'toutes les étoiles' : 'tous les ' + D.FORMES[cr.v].des) : cr.k === 'c' ? 'toutes les pièces ' + D.COULEURS[cr.v].f + 's' : cr.v ? 'toutes les grandes pièces' : 'toutes les petites pièces'; }
  function image(cr) { return cr.k === 'f' ? D.forme(cr.v, -1) : cr.k === 'c' ? D.tache(cr.v) : D.forme(1, -1, { petit: !cr.v }); }
  function piece(x) { return D.forme(x.f, x.c, { petit: x.t === 0 }); }
  types.cerceaux = function (niv, reglage, manche) {
    var p = L.creer(niv, manche, hasard), deux = p.cercles.length > 1, posees = [], reste = p.devine ? 0 : p.pieces.length, mises = [null, null];
    // on an upright screen, one hoop is above the other: everything is bigger
    var haut = window.innerHeight > window.innerWidth * 1.15, W = haut ? (deux ? 440 : 460) : deux ? 720 : 620, H = haut ? (deux ? 644 : 474) : 400;
    var C = haut ? (deux ? [[220, 232], [220, 412]] : [[230, 264]]) : deux ? [[262, 216], [458, 216]] : [[310, 216]], R = haut ? (deux ? 150 : 190) : deux ? 158 : 168, COTES = haut ? ['du haut', 'du bas'] : ['de gauche', 'de droite'];
    var SLOTS = haut ? (deux ? { 1: [[220, 132], [144, 196], [296, 196]], 2: [[220, 512], [144, 448], [296, 448]], 3: [[220, 322], [150, 322], [290, 322]], 0: [[46, 322], [394, 322], [46, 592], [394, 592]] } : { 1: [[150, 214], [254, 172], [318, 262], [178, 330], [262, 378]], 0: [[46, 104], [414, 104], [46, 428], [414, 428]] })
      : deux ? { 1: [[170, 150], [170, 232], [212, 300]], 2: [[550, 150], [550, 232], [508, 300]], 3: [[360, 140], [360, 218], [360, 296]], 0: [[52, 130], [668, 130], [52, 320], [668, 320]] } : { 1: [[236, 170], [330, 150], [384, 230], [256, 268], [330, 310]], 0: [[66, 120], [554, 120], [66, 220], [554, 220], [66, 320], [554, 320]] }, nb = { 0: 0, 1: 0, 2: 0, 3: 0 };
    var bord = C.map(function (c) { return 'M' + (c[0] - R) + ' ' + c[1] + 'a' + R + ' ' + R + ' 0 1 0 ' + 2 * R + ' 0a' + R + ' ' + R + ' 0 1 0 ' + -2 * R + ' 0z'; });
    var s = '<rect class="pre cible" data-z="0" width="' + W + '" height="' + H + '" rx="30"/>';
    C.forEach(function (c, i) { s += '<path class="rond cible r' + i + '" data-z="' + (1 << i) + '" d="' + bord[i] + '"/>'; });
    if (deux) { var mx = (C[0][0] + C[1][0]) / 2, my = (C[0][1] + C[1][1]) / 2, dm = (haut ? C[1][1] - C[0][1] : C[1][0] - C[0][0]) / 2, l = Math.sqrt(R * R - dm * dm), A1 = haut ? (mx - l) + ' ' + my : mx + ' ' + (my - l), A2 = haut ? (mx + l) + ' ' + my : mx + ' ' + (my + l); s += '<path class="rond cible r2" data-z="3" d="M' + A1 + 'A' + R + ' ' + R + ' 0 0 1 ' + A2 + 'A' + R + ' ' + R + ' 0 0 1 ' + A1 + 'z"/>'; }
    bord.forEach(function (d, i) { s += '<path class="cercle c' + i + '" d="' + d + '"/>'; });
    C.forEach(function (c, i) { var X = haut ? c[0] : deux ? [150, 570][i] : 310, Y = haut && i ? H - 44 : 44; s += '<g class="etq' + (p.devine ? ' cible' : '') + '" data-l="' + i + '" transform="translate(' + X + ' ' + Y + ')"></g>'; });
    var racine = el('div', 'parterre cerceaux', '<svg viewBox="0 0 ' + W + ' ' + H + '" role="group" aria-label="Les cerceaux">' + s + '<g class="dedans"></g></svg>'), sv = racine.firstChild, dedans = sv.querySelector('.dedans'), etqs = sv.querySelectorAll('.etq');
    racine.style.setProperty('--w', W / 100); racine.style.setProperty('--h', H / 100); ctx.zone.appendChild(racine);
    function etiquette(i, cr) {
      var large = !cr ? 120 : tendre() ? 92 : 168; etqs[i].innerHTML = '<g class="bouge"><rect x="' + -large / 2 + '" y="-38" width="' + large + '" height="76" rx="18"/>' + (cr ? place(image(cr), tendre() ? -29 : -78, -29, 58) + (cr.non ? '<path class="barre" d="M' + (tendre() ? '-26 26 26 -26' : '-75 26 -23 -26') + '"/>' : '') + (tendre() ? '' : '<text x="26" y="8">' + mot(cr) + '</text>') : '<text class="quoi" y="13">?</text>') + '</g>';
      etqs[i].setAttribute('aria-label', cr ? mot(cr) : 'Étiquette à trouver');
    }
    C.forEach(function (x, i) { etiquette(i, p.devine ? null : p.cercles[i]); });
    function range(x, z, anime) { var q = SLOTS[z][nb[z]++ % SLOTS[z].length], g = document.createElementNS('http://www.w3.org/2000/svg', 'g'); g.setAttribute('class', 'mise' + (anime ? ' neuve' : '')); g.innerHTML = place(piece(x), q[0] - 36, q[1] - 36, 72); dedans.appendChild(g); posees.push({ x: x, z: z, g: g }); }
    if (p.devine) { p.pieces.forEach(function (x) { range(x, A.zone(p.cercles, x)); }); p.choix.forEach(function (cr, i) { var b = bouton('piece etiq', '<i>' + image(cr) + '</i><span>' + mot(cr) + '</span>', mot(cr)); b.dataset.i = i; ctx.pieces.appendChild(b); }); }
    else p.pieces.forEach(function (x, i) { var nom = o.nomPiece(x.f, x.c); if (p.taille) nom = nom.replace(/^(une?) /, '$1 ' + (x.t ? 'grand' : 'petit') + (x.f === 3 ? 'e' : '') + ' '); var b = bouton('piece forme', piece(x), maj(nom)); b.dataset.i = i; ctx.pieces.appendChild(b); });
    ctx.mesure({ cols: W / 100, rows: H / 100, mx: 34, my: 34, max: haut ? 200 : 150, pmax: tendre() ? 92 : 80 });
    function pourquoi(x, z) {
      for (var i = 0; i < p.cercles.length; i++) { var cr = p.cercles[i], bon = A.respecte(cr, x); if (bon !== !!(z & (1 << i))) { ctx.montre(etqs[i], 'montre'); return estIl(cr, x) + ' : ' + (bon ? 'elle va dans le cerceau' : 'elle ne va pas dans le cerceau') + ' « ' + mot(cr) + ' ».'; } } return '';
    }
    function juge() {
      var a = p.choix[mises[0]], b = p.choix[mises[1]], i, k, l = [a, b];
      for (i = 0; i < 2; i++) for (k = 0; k < posees.length; k++) { var in_ = !!(posees[k].z & (1 << i)), dit = A.respecte(l[i], posees[k].x); if (in_ !== dit) {
        ctx.montre(posees[k].g, 'montre'); secoue(etqs[i].firstChild); var cote = COTES[i], j = i; ctx.choisir(null);
        dis('Regarde la pièce qui bouge, ' + (in_ ? 'dans le cerceau ' : 'hors du cerceau ') + cote + '. ' + estIl(l[i], posees[k].x) + ' : ce n’est pas la bonne étiquette.');
        ctx.apres(1400, function () { enleve(j); }); return; } }
      C.forEach(function (x, i) { etqs[i].classList.add('juste'); }); ctx.gagne();
    }
    function enleve(i) { if (mises[i] === null) return; var b = ctx.pieces.querySelector('.piece[data-i="' + mises[i] + '"]'); if (b) { b.disabled = false; b.classList.remove('partie'); } mises[i] = null; etiquette(i, null); }
    ctx.poseur({ poser: function (pc, c) {
      if (p.devine) { var l = +c.dataset.l; if (c.dataset.l === undefined) return; enleve(l); mises[l] = +pc.dataset.i; pc.disabled = true; pc.classList.add('partie'); etiquette(l, p.choix[mises[l]]); son.pose(); ctx.choisir(null); if (mises[0] !== null && mises[1] !== null) ctx.apres(400, juge); return; }
      if (c.dataset.z === undefined) return;
      var x = p.pieces[+pc.dataset.i], z = +c.dataset.z;
      if (A.zone(p.cercles, x) !== z) { secoue(pc); dis(pourquoi(x, z)); return; }
      range(x, z, true); pc.disabled = true; pc.classList.add('partie'); son.pose(); ctx.choisir(null); if (!--reste) ctx.gagne();
    }, sansChoixCase: true, toucher: function (c) { if (p.devine && c.dataset.l !== undefined && mises[+c.dataset.l] !== null) { enleve(+c.dataset.l); son.ote(); } return true; } });
    function indice() {
      if (p.devine) { var i = mises[0] !== null && p.choix[mises[0]] === p.cercles[0] ? 1 : 0; ctx.montre(posees.filter(function (q) { return q.z & (1 << i); }).map(function (q) { return q.g; }), 'montre'); ctx.note('Regarde toutes les pièces du cerceau ' + COTES[i] + ' : qu’ont-elles de pareil ? Et vérifie que dehors, personne ne l’a.'); return; }
      var b = ctx.pieces.querySelector('.piece:not(:disabled)'); if (!b) return; var x = p.pieces[+b.dataset.i], z = A.zone(p.cercles, x); ctx.montre(b, 'montre');
      ctx.note(p.cercles.map(function (cr) { return estIl(cr, x) + '.'; }).join(' ') + ' ' + (z === 0 ? 'Elle reste dehors, sur l’herbe.' : z === 3 ? 'Elle va là où les deux cerceaux se croisent.' : deux ? 'Elle va dans un seul cerceau.' : 'Elle va dans le cerceau.'));
    }
    return { p: p, indice: indice, etat: function () { return { mises: mises.slice() }; },
      consigne: p.devine ? 'Les étiquettes des cerceaux sont tombées. Qu’est-ce que les pièces d’un même cerceau ont de pareil ? Remets les deux bonnes étiquettes.'
        : deux ? 'Range chaque pièce. Si elle a les deux qualités, elle va là où les cerceaux se croisent. Si elle n’en a aucune, elle reste sur l’herbe.'
          : 'Dans le cerceau, mets ' + tousLes(p.cercles[0]) + '. Le reste va sur l’herbe.',
      bilan: p.devine ? 'À retenir : une étiquette est bonne si tout ce qui est dedans lui va, et rien de ce qui est dehors.' : deux ? 'À retenir : là où les cerceaux se croisent, les deux choses sont vraies en même temps.' : 'Ce qui suit la règle est dedans. Tout le reste est dehors.' };
  };

  // =====================================================================================================
  // THE QUEUE: who is in front of whom
  // =====================================================================================================
  types.file = function (niv) {
    var p = L.creer(niv, 0, hasard), n = p.n, qui = L.melange(Object.keys(D.ANIMAUX), hasard).slice(0, n), ou = [], cases = [], pieces = [], cartes = [], i, ORD = ['premier', 'deuxième', 'troisième', 'quatrième'];
    for (i = 0; i < n; i++) ou.push(-1);
    function nom(a) { return D.info(qui[a]).le; }
    function rang(h) { return h === n - 1 ? 'dernier' : ORD[h]; }
    function phrase(c) {
      var a = maj(nom(c.a)); return c.t === 'oui' ? a + ' est ' + (c.h === 0 ? 'en tête' : c.h === n - 1 ? 'tout au bout' : 'à la place numéro ' + (c.h + 1)) : c.t === 'non' ? a + ' n’est pas ' + (c.h === 0 ? 'en tête' : c.h === n - 1 ? 'tout au bout' : 'à la place numéro ' + (c.h + 1))
        : c.t === 'gauche' ? a + ' est juste devant ' + nom(c.b) : c.t === 'avant' ? a + ' est avant ' + nom(c.b) : a + ' et ' + nom(c.b) + ' se suivent';
    }
    var racine = el('div', 'attente-file'), zi = el('ol', 'billets'), rue = el('div', 'quai');
    p.indices.forEach(function (c) {
      var d = el('li', 'billet ' + c.t), v = el('span', 'vue'); v.appendChild(jeton(qui[c.a]));
      if (c.b === undefined) v.appendChild(el('span', 'num' + (c.t === 'non' ? ' barre' : ''), String(c.h + 1))); else { v.appendChild(el('span', 'lien', c.t === 'gauche' ? '' : c.t === 'avant' ? '…' : '↔')); v.appendChild(jeton(qui[c.b])); }
      d.appendChild(v); if (!tendre()) d.appendChild(el('span', 'dit', phrase(c) + '.')); else d.setAttribute('aria-label', phrase(c)); cartes.push(d); zi.appendChild(d);
    });
    rue.appendChild(el('span', 'porche', '<svg viewBox="0 0 100 140" aria-hidden="true"><path d="M8 138V56a42 42 0 0 1 84 0v82" fill="#c98d4f" stroke="#1d2b4f" stroke-width="4"/><path d="M22 138V58a28 28 0 0 1 56 0v80z" fill="#fff6e4" stroke="#1d2b4f" stroke-width="4"/><path d="M34 92h32M54 80l12 12-12 12" transform="rotate(180 50 92)" fill="none" stroke="#1d4fa8" stroke-width="6" stroke-linecap="round" stroke-linejoin="round"/></svg>'));
    for (i = 0; i < n; i++) { var b = bouton('case cible', '', 'Place ' + (i + 1)); b.dataset.h = i; b.dataset.n = i + 1; cases.push(b); rue.appendChild(b); }
    racine.appendChild(zi); racine.appendChild(rue); ctx.zone.appendChild(racine);
    qui.forEach(function (x, a) { var pc = jeton(x, 'button', 'piece'); pc.type = 'button'; pc.dataset.a = a; pc.setAttribute('aria-label', maj(D.info(x).le)); pieces.push(pc); ctx.pieces.appendChild(pc); });
    ctx.mesure(function (W, H) { var c = Math.min(150, (W - 40) / (n + 1.1)); return { cols: n + 1.1, rows: 1.3, mx: 40, my: zi.offsetHeight + 40, max: 150, pmax: 96 }; });
    function rendre(a) { var h = ou[a]; if (h < 0) return; ou[a] = -1; cases[h].innerHTML = ''; cases[h].classList.remove('pose'); pieces[a].disabled = false; pieces[a].classList.remove('partie'); }
    function occupant(h) { return ou.indexOf(h); }
    function verifier() {
      if (ou.some(function (h) { return h < 0; })) return; var faux = p.indices.filter(function (c) { return !L.qui.vrai(c, ou); }); if (!faux.length) { cases.forEach(function (c, i) { c.style.setProperty('--i', i); c.classList.add('content'); }); ctx.gagne(); return; }
      var c = faux[0]; ctx.montre(cartes[p.indices.indexOf(c)], 'montre'); ctx.montre(cases[ou[c.a]], 'montre-c'); dis(phrase(c) + '. Regarde ta file : ce n’est pas encore ça.');
    }
    ctx.poseur({ poser: function (pc, c) { var a = +pc.dataset.a, h = +c.dataset.h; if (occupant(h) >= 0) rendre(occupant(h)); ou[a] = h; c.innerHTML = ''; c.appendChild(jeton(qui[a])); c.classList.add('pose'); pc.disabled = true; pc.classList.add('partie'); son.pose(); ctx.choisir(null); if (ou.every(function (h) { return h >= 0; })) ctx.apres(600, verifier); },
      toucher: function (c) { var a = occupant(+c.dataset.h); if (a < 0) return false; rendre(a); son.ote(); return true; } });
    function indice() {
      var a, h, pre = '', m = [], connu, s; for (a = 0; a < n; a++) if (ou[a] >= 0 && ou[a] !== p.sol[a]) { pre = maj(nom(a)) + ' n’est pas à la bonne place. '; rendre(a); break; }
      for (a = 0; a < n; a++) { m.push([]); for (h = 0; h < n; h++) m[a].push(ou[a] === h ? 1 : ou[a] >= 0 || occupant(h) >= 0 ? -1 : 0); }
      // one thing that is certain, with as few clues as possible
      for (var tour = 0; tour < 30; tour++) { s = L.qui.pas(p.indices, n, m); if (!s || s.d.val === 1) break; m[s.d.a][s.d.h] = -1; }
      if (!s) return; s.indices.forEach(function (i) { ctx.montre(cartes[i], 'montre'); }); ctx.montre(pieces[s.d.a], 'montre');
      ctx.montre(cases[s.d.h], 'montre-c'); connu = s.d.h; ctx.note(pre + 'On peut être sûr pour ' + nom(s.d.a) + ' : sa place est le numéro ' + (connu + 1) + '. Relis les billets, tu verras pourquoi.');
    }
    return { p: p, indice: indice, consigne: tendre() ? p.indices.map(function (c) { return phrase(c) + '.'; }).join(' ') + ' Le numéro 1 est tout près de la porte. Mets chaque animal à sa place.' : 'Lis les billets, puis mets chaque animal à sa place. Le numéro 1 est le plus près de la porte.',
      bilan: tendre() ? 'Devant, derrière, juste devant : chaque petit mot compte.' : 'À retenir : commence par le billet qui ne laisse qu’un choix, puis sers-toi de ce que tu as déjà trouvé.' };
  };

  // =====================================================================================================
  // THE POTS: only one at a time, never a big one on a small one
  // =====================================================================================================
  types.pots = function (niv, reglage, manche) {
    var p = L.creer(niv, manche, hasard), n = p.n, pos = p.dep.slice(), prise = -1, coups = 0, tours = [], TEINTES = ['#e9504a', '#f7c12a', '#4fae5a', '#3f8fd6'], racine = el('div', 'tours'), t, fini = false;
    for (t = 0; t < 3; t++) { var b = bouton('tourPots cible' + (t === 2 ? ' arrivee' : ''), '<span class="pile"></span><span class="socle"></span>', 'Pile ' + (t + 1)); b.dataset.t = t; tours.push(b); racine.appendChild(b); }
    ctx.zone.appendChild(racine); var compteur = el('span', 'pasRestants', '<b>0</b><small>coup</small>'); if (!tendre()) ctx.outil.appendChild(compteur);
    ctx.mesure(function (W, H) { var h = Math.max(0.25, Math.min(0.44, (H - 90) / (W / 3.3) / (n + 2))); racine.style.setProperty('--hp', h); racine.style.setProperty('--nb', n); return { cols: 3.3, rows: 0.5 + n * (h + 0.05), mx: 30, my: 50, max: 250 }; });
    function haut(t) { for (var i = 0; i < n; i++) if (pos[i] === t) return i; return -1; }
    function dessine() {
      tours.forEach(function (b, t) { var z = b.querySelector('.pile'), i; z.innerHTML = ''; for (i = 0; i < n; i++) if (pos[i] === t) { var q = el('span', 'pot' + (i === prise ? ' leve' : '')); q.style.setProperty('--l', 0.42 + 0.5 * i / Math.max(1, n - 1)); q.style.setProperty('--t', TEINTES[i]); q.dataset.i = i; z.appendChild(q); } b.classList.toggle('vise', prise >= 0 && pos[prise] !== t); });
      compteur.firstChild.textContent = coups; compteur.lastChild.textContent = coups > 1 ? 'coups' : 'coup';
    }
    dessine();
    function toucher(c) {
      if (fini) return true; var t = +c.dataset.t, h = haut(t);
      if (prise < 0) { if (h < 0) { ctx.note('Cette place est vide. Touche d’abord une pile qui a des pots.'); return true; } prise = h; son.prend(); dessine(); return true; }
      if (pos[prise] === t) { prise = -1; son.pose(); dessine(); return true; }
      if (h >= 0 && h < prise) { secoue(c); prise = -1; dessine(); dis('Ce pot est plus grand : il casserait le petit pot du dessous. Un pot se pose sur un plus grand, ou par terre.'); return true; }
      pos[prise] = t; prise = -1; coups++; son.pose(); dessine();
      if (pos.every(function (x) { return x === 2; })) { fini = true; mod.bilan = tendre() ? 'Pour déplacer le grand pot, il faut d’abord ranger les petits ailleurs.' : 'Tu as joué ' + fois(coups, 'coup') + '. ' + (coups === p.mini ? 'C’est le plus court chemin !' : 'On peut y arriver en ' + p.mini + '.') + ' À retenir : avant de bouger le plus grand pot, il faut ranger tous les autres sur une seule pile.'; ctx.gagne(); }
      return true;
    }
    function indice() {
      if (prise >= 0) { prise = -1; dessine(); } var c = A.resoudrePots(pos)[0], g = n - 1; while (g > 0 && pos[g] === 2) g--;
      ctx.montre(tours[c[0]].querySelector('.pot'), 'montre'); ctx.montre(tours[c[1]], 'montre-c'); ctx.note((tendre() ? 'Il faut libérer le plus grand pot.' : 'Le but, c’est de libérer le plus grand pot qui n’est pas encore arrivé, et de lui laisser la pile de droite vide.') + ' Déplace le pot qui bouge vers la pile qui brille.');
    }
    ctx.poseur({ sansChoixCase: true, poser: function () {}, toucher: toucher });
    var mod = { p: p, indice: indice, etat: function () { return { pos: pos.slice(), prise: prise }; }, consigne: 'Mets tous les pots au soleil, à droite. Un seul pot à la fois, et jamais un grand sur un petit ! Touche une pile, puis une autre.' };
    return mod;
  };

  // =====================================================================================================
  // THE CROSSING
  // =====================================================================================================
  types.traversee = function (niv) {
    var p = L.creer(niv, 0, hasard), n = p.qui.length, cote = p.dep.slice(), bord = [], voyages = 0, gele = false, racine = el('div', 'riviere' + (p.qui.length > 3 ? ' six' : '')), rives = [el('div', 'rive g'), el('div', 'rive d')], eau = el('div', 'eau'), barque = el('div', 'barque', '<span class="places"></span><svg viewBox="0 0 200 60" aria-hidden="true"><path d="M6 8h188c-6 30-24 46-48 46H54C30 54 12 38 6 8Z" fill="#c98d4f" stroke="#1d2b4f" stroke-width="5" stroke-linejoin="round"/><path d="M16 24h168" stroke="#7d5126" stroke-width="4"/></svg>'), gens = [];
    racine.appendChild(rives[0]); eau.appendChild(barque); racine.appendChild(eau); racine.appendChild(rives[1]); ctx.zone.appendChild(racine); var places = barque.querySelector('.places'), rameur = p.rameur ? jeton('herisson', 'span', 'rameur') : null;
    var LES = { renard: 'le renard', lapin: 'le lapin', carotte: 'la carotte' };
    p.qui.forEach(function (q, i) { var b = q === 'carotte' ? bouton('passager objet', D.carotte()) : jeton(q, 'button', 'passager'); b.type = 'button'; b.dataset.i = i; b.setAttribute('aria-label', maj(LES[q])); b.addEventListener('click', function () { monter(i); }); gens.push(b); });
    var compteur = el('span', 'pasRestants', '<b>0</b><small>voyage</small>'), vogue = grand('grand voguer', 'Traverser <i>➜</i>', '', partir); ctx.outil.appendChild(compteur); ctx.outil.appendChild(vogue);
    ctx.mesure(function (W, H) { var debout = H > W * 0.95; racine.classList.toggle('debout', debout); return debout ? { cols: 4.6, rows: n > 3 ? 6.4 : 5, mx: 24, my: 24, max: 110 } : { cols: n > 3 ? 9 : 7.6, rows: n > 3 ? 3.6 : 3.7, mx: 24, my: 24, max: 138 }; });
    function dessine() {
      gens.forEach(function (b, i) { (bord.indexOf(i) >= 0 ? places : rives[cote[i]]).appendChild(b); }); if (rameur) places.appendChild(rameur);
      racine.classList.toggle('la', cote[n] === 1); compteur.firstChild.textContent = voyages; compteur.lastChild.textContent = voyages > 1 ? 'voyages' : 'voyage'; vogue.disabled = !rameur && !bord.length; vogue.querySelector('i').textContent = cote[n] ? '⬅' : '➜';
    }
    dessine();
    function monter(i) {
      if (gele || ctx.fini()) return; son.reveil(); ctx.calme(); var k = bord.indexOf(i);
      if (k >= 0) { bord.splice(k, 1); son.ote(); } else if (cote[i] !== cote[n]) { secoue(barque); ctx.note('La barque est sur l’autre rive. Il faut d’abord la ramener.'); return; }
      else if (bord.length >= p.places) { secoue(barque); ctx.note(p.rameur ? 'La barque est petite : le hérisson n’emmène qu’un seul passager à la fois.' : 'La barque n’a que deux places.'); return; } else { bord.push(i); son.pose(); }
      dessine();
    }
    function partir() {
      if (gele || ctx.fini() || vogue.disabled) return; ctx.calme(); var avant = cote.slice(), mal; cote = A.voguer(cote, bord); mal = A.danger(p.cas, cote); var emmenes = bord; bord = []; voyages++; son.pas(voyages); dessine();
      if (mal) {
        gele = true; rives[mal[2]].classList.add('alerte'); var ici = mal[2] ? 'Sur la rive de droite' : 'Sur la rive de gauche';
        ctx.faute(ici + (p.cas === 'trio' ? ', ' + LES[mal[0]] + ' est seul avec ' + LES[mal[1]] + ' : il va ' + (mal[1] === 'carotte' ? 'la' : 'le') + ' croquer !' : ', il y a ' + fois(mal[3], 'renard') + ' pour ' + fois(mal[4], 'lapin') + ' : les renards sont les plus nombreux !') + ' On revient en arrière.', { suite: true });
        ctx.apres(2600, function () { rives[mal[2]].classList.remove('alerte'); cote = avant; voyages--; bord = emmenes; gele = false; dessine(); }); return;
      }
      if (cote.every(function (x) { return x === 1; })) { mod.bilan = 'Tu as fait ' + voyages + ' voyages. ' + (voyages === p.mini ? 'C’est le moins possible !' : 'On peut y arriver en ' + p.mini + '.') + ' À retenir : parfois, il faut ramener quelqu’un en arrière pour avancer.'; ctx.gagne(); }
    }
    function indice() {
      if (gele) return; var s = A.resoudreTraversee(p.cas, cote), v = s[0]; bord = []; dessine(); v.forEach(function (i) { ctx.montre(gens[i], 'montre'); }); ctx.montre(vogue, 'montre');
      ctx.note(!v.length ? 'Ici, tout le monde peut rester ensemble : le hérisson repart tout seul.' : (cote[n] ? 'Il faut ramener quelqu’un : ' : 'Essaie d’emmener ') + (v.length > 1 && p.qui[v[0]] === p.qui[v[1]] ? (p.qui[v[0]] === 'lapin' ? 'deux lapins' : 'deux renards') : v.map(function (i) { return LES[p.qui[i]].replace(/^le /, p.rameur ? 'le ' : 'un '); }).join(' et ')) + '. Regarde bien qui reste ensemble.');
    }
    ctx.poseur({ poser: function () {} });
    var mod = { p: p, indice: indice, etat: function () { return { cote: cote.slice(), bord: bord.slice(), gele: gele }; },
      consigne: p.cas === 'trio' ? 'Le hérisson fait traverser la rivière au renard, au lapin et à la carotte, un seul à la fois. Sans lui, le renard croque le lapin, et le lapin croque la carotte !' : 'Fais traverser tout le monde. La barque a deux places, et il faut quelqu’un pour ramer. Sur chaque rive, les renards ne doivent jamais être plus nombreux que les lapins, s’il y a des lapins.' };
    return mod;
  };

  // =====================================================================================================
  // ALL THE WAYS
  // =====================================================================================================
  function chapeau(c) { var k = D.COULEURS[c]; return '<path d="M24 34C26 8 40 2 50 2s24 6 26 32Z" fill="' + k.hex + '" stroke="' + k.ombre + '" stroke-width="3"/><rect x="18" y="29" width="64" height="11" rx="5.5" fill="' + k.ombre + '"/><circle cx="50" cy="4" r="6" fill="#fff" stroke="' + k.ombre + '" stroke-width="3"/>'; }
  function echarpe(c) { var k = D.COULEURS[c]; return '<path d="M22 88c16 12 40 12 56 0l3 12c-18 12-44 12-62 0Z" fill="' + k.hex + '" stroke="' + k.ombre + '" stroke-width="3" stroke-linejoin="round"/><path d="M62 98l14-2 4 26-16 2Z" fill="' + k.hex + '" stroke="' + k.ombre + '" stroke-width="3" stroke-linejoin="round"/>'; }
  function habille(h, e) { return '<svg viewBox="0 -6 100 134" aria-hidden="true">' + place(D.animal('chat'), 10, 16, 80) + (e === null ? '<path class="vide" d="M22 90c16 12 40 12 56 0"/>' : echarpe(e)) + (h === null ? '<path class="vide" d="M24 32C26 8 40 2 50 2s24 6 26 30Z"/>' : chapeau(h)) + '</svg>'; }
  types.tous = function (niv, reglage, manche) {
    var p = L.creer(niv, manche, hasard), S = p.sorte, k = p.places, choix = [], trouves = [], racine = el('div', 'tous ' + S), atelier = el('div', 'essai'), mur = el('div', 'mur'), cases = [], i, tenue = S === 'tenues';
    for (i = 0; i < k; i++) choix.push(null);
    if (tenue) atelier.appendChild(el('span', 'mannequin', habille(null, null))); else for (i = 0; i < k; i++) { var b = bouton('case cible', '', 'Place ' + (i + 1)); b.dataset.s = i; cases.push(b); atelier.appendChild(b); }
    racine.appendChild(atelier); racine.appendChild(mur); ctx.zone.appendChild(racine);
    function dessin(v, s) { return tenue ? (s ? '<svg viewBox="12 78 76 50" aria-hidden="true">' + echarpe(p.choix[1][v]) + '</svg>' : '<svg viewBox="10 -6 80 50" aria-hidden="true">' + chapeau(p.choix[0][v]) + '</svg>') : S === 'nombres' ? '<b>' + p.choix[v] + '</b>' : D.animal(p.choix[v]); }
    function nom(v, s) { return tenue ? (s ? 'l’écharpe ' : 'le chapeau ') + D.COULEURS[p.choix[s][v]][s ? 'f' : 'nom'] : S === 'nombres' ? String(p.choix[v]) : D.info(p.choix[v]).le; }
    (tenue ? [0, 1] : [0]).forEach(function (s) { (tenue ? p.choix[s] : p.choix).forEach(function (x, v) { var b = S === 'paires' ? jeton(x, 'button', 'piece') : bouton('piece ' + (tenue ? 'habit' : 'chiffre'), dessin(v, s)); b.type = 'button'; b.dataset.s = s; b.dataset.v = v; b.setAttribute('aria-label', maj(nom(v, s))); ctx.pieces.appendChild(b); }); });
    var garde = grand('garder', 'Garder', '', garder), fin = grand('tout', 'J’ai tout&nbsp;!', 'J’ai tout trouvé', tout); ctx.outil.appendChild(garde); ctx.outil.appendChild(fin);
    ctx.mesure(function (W, H) {
      var large = W > H * 1.15, nb = Math.max(p.sol.length, 6); racine.classList.toggle('large', large); var par = tenue ? p.choix[1].length : S === 'paires' ? (large ? 4 : 3) : 3; mur.style.setProperty('--par', par); var l = Math.ceil(nb / par), larg = S === 'nombres' ? k * 0.36 + 0.3 : S === 'paires' ? 1.15 : 0.66, haut = tenue ? 0.86 : 0.64;
      return large ? { cols: (tenue ? 1.9 : k * 1.05) + par * larg + 0.3, rows: Math.max(tenue ? 2.5 : 1.3, l * haut + 0.2), mx: 80 + par * 8, my: 46 + l * 6, max: 150, pmax: 84 } : { cols: Math.max(tenue ? 2 : k * 1.1, par * larg + 0.2), rows: (tenue ? 1.9 : 1.15) + l * haut + 0.1, mx: 40 + par * 8, my: 60 + l * 6, max: 200, pmax: 84 };
    });
    function cle(c) { c = c.slice(); if (S === 'paires') c.sort(); return c.join('-'); }
    function affiche() {
      if (tenue) atelier.firstChild.innerHTML = habille(choix[0] === null ? null : p.choix[0][choix[0]], choix[1] === null ? null : p.choix[1][choix[1]]);
      else cases.forEach(function (b, i) { b.innerHTML = choix[i] === null ? '' : S === 'nombres' ? '<b>' + p.choix[choix[i]] + '</b>' : ''; if (choix[i] !== null && S === 'paires') b.appendChild(jeton(p.choix[choix[i]])); });
      var plein = choix.every(function (x) { return x !== null; }); garde.disabled = !plein; garde.classList.toggle('pret', plein && trouves.indexOf(cle(choix)) < 0);
      Array.prototype.forEach.call(ctx.pieces.children, function (b) { b.classList.toggle('mis', tenue ? choix[+b.dataset.s] === +b.dataset.v : !p.repete && choix.indexOf(+b.dataset.v) >= 0); });
    }
    function vignette(c) { var q = c.split('-').map(Number), v = el('span', 'vignette'); v.dataset.c = c; if (tenue) v.innerHTML = habille(p.choix[0][q[0]], p.choix[1][q[1]]); else if (S === 'nombres') v.innerHTML = '<b>' + q.map(function (x) { return p.choix[x]; }).join('') + '</b>'; else q.forEach(function (x) { v.appendChild(jeton(p.choix[x])); }); return v; }
    affiche();
    function poser(pc) {
      var v = +pc.dataset.v, s = +pc.dataset.s; if (!tenue) { if (!p.repete && choix.indexOf(v) >= 0) { ctx.note(S === 'nombres' ? 'Ce chiffre est déjà pris : chacun sert une seule fois.' : 'Cet animal est déjà dans l’équipe.'); return; } s = choix.indexOf(null); if (s < 0) { ctx.note('C’est complet. Touche Garder, ou touche une place pour la vider.'); return; } }
      choix[s] = v; son.prend(); affiche();
    }
    function garder() {
      if (ctx.fini() || garde.disabled) return; ctx.calme(); var c = cle(choix), deja = trouves.indexOf(c) >= 0;
      if (deja) { ctx.montre(mur.querySelector('[data-c="' + c + '"]'), 'montre'); dis(S === 'paires' ? 'Cette équipe y est déjà : les deux mêmes amis, dans un ordre ou dans l’autre, c’est la même équipe.' : tenue ? 'Cette tenue y est déjà. Change une seule chose à la fois.' : 'Ce nombre y est déjà.'); return; }
      trouves.push(c); mur.appendChild(vignette(c)); son.pose(); if (!tenue) for (var i = 0; i < k; i++) choix[i] = null; affiche();
    }
    function groupe(v) { return p.sol.filter(function (c) { return +c.split('-')[0] === v; }); }
    function trou() { var n = tenue ? p.choix[0].length : p.choix.length, v, g, m; for (v = 0; v < n; v++) { g = groupe(v); m = g.filter(function (c) { return trouves.indexOf(c) >= 0; }).length; if (m < g.length) return { v: v, a: m, sur: g.length }; } return null; }
    function conseil(t) {
      ctx.montre(ctx.pieces.querySelector('.piece[data-s="0"][data-v="' + t.v + '"]'), 'montre'); groupe(t.v).forEach(function (c) { ctx.montre(mur.querySelector('[data-c="' + c + '"]'), 'montre-u'); });
      return tenue ? 'Garde ' + nom(t.v, 0) + ', et essaie-le avec chaque écharpe.' : S === 'nombres' ? 'Cherche tous les nombres qui commencent par ' + p.choix[t.v] + ', du plus petit au plus grand.' : 'Garde ' + nom(t.v) + ', et donne-lui chaque ami, un par un.';
    }
    function tout() {
      if (ctx.fini()) return; ctx.calme(); var t = trou(); if (t) { dis('Il en manque encore ' + (p.sol.length - trouves.length) + '. ' + conseil(t)); return; }
      p.sol.forEach(function (c) { mur.appendChild(mur.querySelector('[data-c="' + c + '"]')); }); mur.classList.add('range');
      var a = p.choix.length, s = [], i; for (i = a - 1; i > 0; i--) s.push(i);
      mod.bilan = tenue ? p.choix[0].length + ' chapeaux, et ' + p.choix[1].length + ' écharpes pour chacun : ' + p.choix[0].length + ' × ' + p.choix[1].length + ' = ' + p.sol.length + ' tenues.' : S === 'nombres' ? (p.repete ? '3 choix pour le premier chiffre, 3 pour le deuxième : 3 × 3 = 9 nombres.' : '3 choix pour le premier chiffre, puis 2, puis 1 : 3 × 2 × 1 = 6 nombres.') : 'Le premier animal a ' + (a - 1) + ' amis possibles, le suivant un de moins, et ainsi de suite : ' + s.join(' + ') + ' = ' + p.sol.length + ' équipes.';
      ctx.gagne();
    }
    function indice() { var t = trou(); if (!t) { ctx.montre(fin, 'montre'); ctx.note('Il ne manque plus rien : dis-le !'); return; } ctx.note('Pour ne rien oublier, on range ses essais. ' + conseil(t)); }
    ctx.poseur({ direct: true, poser: poser, toucher: function (c) { var s = +c.dataset.s; if (choix[s] !== null && choix[s] !== undefined) { choix[s] = null; son.ote(); affiche(); } return true; } });
    var mod = { p: p, indice: indice, etat: function () { return { trouves: trouves.slice() }; },
      consigne: tenue ? 'Trouve toutes les tenues différentes du chat : un chapeau et une écharpe. Garde chacune, puis dis quand tu as tout.' : S === 'nombres' ? (p.repete ? 'Écris tous les nombres à deux chiffres possibles avec ces chiffres. On peut mettre deux fois le même.' : 'Écris tous les nombres à trois chiffres possibles. Chaque chiffre sert une seule fois.') : 'Forme toutes les équipes de deux. Garde chaque équipe, puis dis quand tu as tout.' };
    return mod;
  };

  // =====================================================================================================
  // BUCKETS
  // =====================================================================================================
  types.seaux = function (niv, reglage, manche) {
    var p = L.creer(niv, manche, hasard), e = [0, 0], choisi = null, coups = 0, racine = el('div', 'fontaine'), ids = ['eau', 0, 1, 'herbe'], bs = {}, H = Math.max.apply(0, p.seaux), fini = false;
    ids.forEach(function (id) {
      var b = bouton('lieu cible ' + (typeof id === 'number' ? 'seau' : id), '', id === 'eau' ? 'L’étang' : id === 'herbe' ? 'L’herbe' : 'Le seau de ' + p.seaux[id] + ' litres'); b.dataset.q = id; bs[id] = b; racine.appendChild(b);
      if (id === 'eau') b.innerHTML = '<svg viewBox="0 0 120 120" aria-hidden="true"><ellipse cx="60" cy="74" rx="56" ry="36" fill="#3f8fd6" stroke="#1d2b4f" stroke-width="4"/><path d="M26 68q9-8 18 0t18 0M52 88q9-8 18 0t18 0" fill="none" stroke="#fff" stroke-width="5" stroke-linecap="round" opacity=".8"/><path d="M96 46V14M104 52V24" stroke="#4e9e4b" stroke-width="5" stroke-linecap="round"/></svg><small>étang</small>';
      if (id === 'herbe') b.innerHTML = '<svg viewBox="0 0 120 120" aria-hidden="true"><path d="M6 106c0-30 24-40 54-40s54 10 54 40Z" fill="#8fd273" stroke="#1d2b4f" stroke-width="4"/><path d="M30 74l-6-26M40 70l2-30M60 66V34M80 70l4-28M92 76l8-24" stroke="#4e9e4b" stroke-width="6" stroke-linecap="round"/></svg><small>vider</small>';
    });
    ctx.zone.appendChild(racine); var compteur = el('span', 'pasRestants', '<b>0</b><small>coup</small>'); ctx.outil.appendChild(compteur);
    ctx.mesure(function (W, H) { var debout = H > W * 0.95; racine.classList.toggle('debout', debout); return debout ? { cols: 2.3, rows: 2.35, mx: 24, my: 40, max: 280 } : { cols: 4.3, rows: 1.5, mx: 50, my: 30, max: 262 }; });
    function seau(i) {
      var c = p.seaux[i], h = 30 + 96 * c / H, y0 = 146 - h, n = e[i], yn = 146 - h * n / c, s = '', k; for (k = 1; k < c; k++) s += '<path d="M' + (24 + 8 * (1 - k / c)) + ' ' + (146 - h * k / c) + 'h12" stroke="#1d2b4f" stroke-width="2.500"/>';
      function x(y) { return 22 + 14 * (y - y0) / h; } var bas = 'M' + x(yn) + ' ' + yn + 'L36 146H104L' + (140 - x(yn)) + ' ' + yn + 'Z';
      return '<svg viewBox="0 0 140 166" aria-hidden="true"><path d="M30 ' + (y0 + 6) + 'C30 ' + (y0 - 24) + ' 110 ' + (y0 - 24) + ' 110 ' + (y0 + 6) + '" fill="none" stroke="#8d89a6" stroke-width="5"/><path d="M22 ' + y0 + 'L36 146H104L118 ' + y0 + 'Z" fill="#fff"/>' + (n ? '<path class="niveau" d="' + bas + '" fill="#69b7ef"/>' : '') + '<path d="M22 ' + y0 + 'L36 146H104L118 ' + y0 + 'Z" fill="none" stroke="#1d2b4f" stroke-width="5" stroke-linejoin="round"/>' + s + '</svg><b class="litres">' + n + ' L</b><small>seau de ' + c + ' L</small>';
    }
    function dessine() { [0, 1].forEach(function (i) { bs[i].innerHTML = seau(i); bs[i].setAttribute('aria-label', 'Seau de ' + p.seaux[i] + ' litres : il y a ' + e[i] + ' litres'); }); ids.forEach(function (id) { bs[id].classList.toggle('pris', choisi === id); }); racine.classList.toggle('vise', choisi !== null); compteur.firstChild.textContent = coups; compteur.lastChild.textContent = coups > 1 ? 'coups' : 'coup'; }
    dessine();
    function lire(c) { var q = c.dataset.q; return q === 'eau' || q === 'herbe' ? q : +q; }
    function toucher(c) {
      if (fini) return true; var q = lire(c);
      if (choisi === null) { if (q === 'herbe') { ctx.note('Touche d’abord le seau que tu veux vider.'); return true; } if (q !== 'eau' && !e[q]) { ctx.note('Ce seau est vide. Touche d’abord l’étang pour le remplir.'); return true; } choisi = q; son.prend(); dessine(); return true; }
      if (choisi === q) { choisi = null; dessine(); return true; }
      if (q === 'eau') { if (choisi !== 'eau') q = 'herbe'; } if (choisi === 'eau' && q === 'herbe') { choisi = null; dessine(); return true; }
      if (typeof q === 'number' && e[q] === p.seaux[q]) { choisi = null; dessine(); secoue(bs[q]); ctx.note('Ce seau est déjà plein : plus rien n’y entre.'); return true; }
      e = A.verser(p.seaux, e, [choisi, q]); choisi = null; coups++; son.balance(); dessine();
      if (e.indexOf(p.but) >= 0) { fini = true; bs[e.indexOf(p.but)].classList.add('juste'); mod.bilan = 'Il y a bien ' + p.but + ' litres, en ' + fois(coups, 'coup') + '. ' + (coups === p.mini ? 'C’est le plus court chemin !' : 'On peut y arriver en ' + p.mini + '.') + ' À retenir : ce qui reste dans un seau quand l’autre est plein, c’est une nouvelle mesure.'; ctx.gagne(); }
      else if (coups % 12 === 0) indice(); return true;
    }
    function indice() {
      choisi = null; dessine(); var c = A.resoudreSeaux(p.seaux, e, p.but)[0]; ctx.montre(bs[c[0]], 'montre'); ctx.montre(bs[c[1]], 'montre-c');
      ctx.note(c[0] === 'eau' ? 'Remplis le seau de ' + p.seaux[c[1]] + ' litres à l’étang.' : c[1] === 'herbe' ? 'Vide le seau de ' + p.seaux[c[0]] + ' litres sur l’herbe, pour refaire de la place.' : 'Verse le seau de ' + p.seaux[c[0]] + ' litres dans l’autre, et regarde ce qui reste.');
    }
    ctx.poseur({ sansChoixCase: true, poser: function () {}, toucher: toucher });
    var mod = { p: p, indice: indice, etat: function () { return { e: e.slice() }; }, consigne: 'Lili veut exactement ' + p.but + ' litres d’eau. Touche d’où vient l’eau, puis où elle va. On ne s’arrête que quand un seau est plein, ou vide.' };
    return mod;
  };

  // =====================================================================================================
  // THE LAST FLOWER
  // =====================================================================================================
  types.petales = function (niv, reglage, manche) {
    var p = L.creer(niv, manche, hasard), n = p.n, reste = n, fleurs = [], tour = p.libre ? 'choix' : 'moi', racine = el('div', 'massif'), i, perdu = -1;
    var NOMS = ['marguerite', 'tulipe', 'tournesol', 'violette']; for (i = 0; i < n; i++) { var f = el('span', 'tige', D.fleur(NOMS[i % 4])); f.dataset.i = i; f.style.setProperty('--i', i); fleurs.push(f); racine.appendChild(f); }
    ctx.zone.appendChild(racine);
    ctx.mesure(function (W, H) { var par = n, c; while (par > 4 && (W - 50) / par < (H > W ? 70 : 62)) par = Math.ceil(par / 2) === par ? 4 : Math.ceil(par / 2); racine.style.setProperty('--par', par); c = Math.ceil(n / par); return { cols: par, rows: c * 1.25, mx: 50 + par * 6, my: 50 + c * 8, max: 120, pmax: 84 }; });
    function boutons() {
      ctx.pieces.innerHTML = ''; if (tour === 'choix') { ['Je commence', 'Lili commence'].forEach(function (t, k) { ctx.pieces.appendChild(grand('debut', t, '', function () { if (tour !== 'choix') return; ctx.calme(); son.clic(); debut = k; tour = k ? 'lili' : 'moi'; boutons(); if (k) lili(); else ctx.bulle('À toi : cueille de 1 à ' + p.k + ' fleurs.'); })); }); return; }
      for (var k = 1; k <= p.k; k++) { var b = bouton('piece prendre', '<b>' + k + '</b>', 'Cueillir ' + fois(k, 'fleur')); b.dataset.v = k; b.disabled = tour !== 'moi' || k > reste; ctx.pieces.appendChild(b); }
    }
    var debut = 0; boutons();
    function cueille(k, qui) { for (var j = 0; j < k; j++) { var f = fleurs[--reste]; f.classList.add('cueillie', qui); } son.ote(); }
    function paquets(de) { for (var j = 0; j < de; j++) fleurs[j].classList.toggle('pair', Math.floor(j / (p.k + 1)) % 2 === 0); }
    function lili() {
      tour = 'lili'; boutons(); ctx.apres(900, function () {
        var k = A.bonCoup(reste, p.k) || 1 + Math.floor(hasard() * Math.min(p.k, reste)), avant = reste; cueille(k, 'elle');
        if (!reste) { tour = 'fini'; boutons(); fleurs.forEach(function (f) { f.classList.remove('cueillie'); }); paquets(n);
          ctx.faute('Lili cueille la dernière ! Son secret : elle te laisse toujours ' + (p.k + 1) + ' fleurs, ou ' + 2 * (p.k + 1) + ', ou ' + 3 * (p.k + 1) + '… Ainsi, quoi que tu prennes, elle complète à ' + (p.k + 1) + '.' + (perdu >= 0 ? ' Quand il en restait ' + perdu + ', tu pouvais lui en laisser ' + (perdu - A.bonCoup(perdu, p.k)) + '.' : ''), { fin: true }); return; }
        tour = 'moi'; boutons(); ctx.bulle('Lili a cueilli ' + fois(k, 'fleur') + ' : ' + avant + ' − ' + k + ' = ' + reste + '. À toi !', '');
      });
    }
    ctx.poseur({ direct: true, poser: function (b) {
      if (tour !== 'moi') return; var k = +b.dataset.v; if (k > reste) return; if (A.bonCoup(reste, p.k) && k !== A.bonCoup(reste, p.k)) perdu = reste;
      cueille(k, 'moi'); if (!reste) { tour = 'fini'; paquets(n); mod.bilan = 'Tu as cueilli la dernière fleur ! À retenir : laisse toujours à Lili ' + (p.k + 1) + ' fleurs, ou 2 fois, ou 3 fois ' + (p.k + 1) + '.'; ctx.gagne(); return; } lili();
    } });
    function indice() {
      if (tour === 'lili') return; var b = A.bonCoup(reste, p.k); paquets(reste - (tour === 'moi' ? b : 0));
      if (tour === 'choix') { ctx.note('Range les ' + n + ' fleurs par paquets de ' + (p.k + 1) + '. ' + (b ? 'Il en reste ' + b + ' : commence, et cueille-les.' : 'Il n’en reste aucune : laisse commencer Lili, puis complète chaque fois à ' + (p.k + 1) + '.')); return; }
      ctx.note(reste <= p.k ? 'Il en reste ' + reste + ' : tu peux tout cueillir !' : b ? 'Range les fleurs par paquets de ' + (p.k + 1) + '. Il en reste ' + b + ' en trop : cueille-les, et laisse à Lili des paquets entiers.' : 'Cette fois, tous les paquets de ' + (p.k + 1) + ' sont entiers : c’est Lili qui tient la fin. Joue quand même, elle peut t’apprendre son secret.');
    }
    var mod = { p: p, indice: indice, etat: function () { return { reste: reste, tour: tour }; }, consigne: (p.libre ? 'Chacun son tour, on cueille de 1 à ' + p.k + ' fleurs. Celui qui cueille la dernière gagne. Compte bien : qui doit commencer ?' : 'Chacun son tour, on cueille 1 ou 2 fleurs. Celui qui cueille la dernière gagne. Tu commences !') };
    return mod;
  };

  // =====================================================================================================
  // LABELS: suppose, then check
  // =====================================================================================================
  function coffre(c) { var k = D.COULEURS[c]; return '<svg viewBox="0 0 120 92" aria-hidden="true"><path d="M10 42C10 14 26 6 60 6s50 8 50 36Z" fill="' + k.hex + '" stroke="#1d2b4f" stroke-width="5"/><rect x="8" y="40" width="104" height="46" rx="6" fill="' + k.hex + '" stroke="#1d2b4f" stroke-width="5"/><rect x="8" y="40" width="104" height="10" fill="' + k.ombre + '"/><rect x="49" y="34" width="22" height="28" rx="5" fill="#ffc83d" stroke="#1d2b4f" stroke-width="4"/><circle cx="60" cy="48" r="4" fill="#1d2b4f"/></svg>'; }
  types.etiquettes = function (niv) {
    var p = L.creer(niv, 0, hasard), n = p.n, suppose = -1, marques = [], racine = el('div', 'coffres'), cols = [], i;
    function coul(i) { return D.COULEURS[p.couleurs[i]].nom; }
    function texte(e) { return e.t === 'ici' ? 'Le trésor est ici.' : e.t === 'pasici' ? 'Le trésor n’est pas ici.' : e.t === 'dans' ? 'Le trésor est dans le coffre ' + coul(e.c) + '.' : 'Le trésor n’est pas dans le coffre ' + coul(e.c) + '.'; }
    for (i = 0; i < n; i++) {
      var c = el('div', 'colonneC'), et = el('p', 'pancarte', texte(p.dits[i])), b = bouton('coffre cible', coffre(p.couleurs[i]), 'Coffre ' + coul(i)), vf = el('div', 'vf'); b.dataset.i = i;
      ['vrai', 'faux'].forEach(function (m) { var q = bouton('marqueVF ' + m, m, m); q.dataset.i = i; q.dataset.m = m; q.addEventListener('click', function () { marquer(+q.dataset.i, m === 'vrai'); }); vf.appendChild(q); });
      c.appendChild(et); c.appendChild(vf); c.appendChild(b); c.appendChild(el('small', '', 'coffre ' + coul(i))); cols.push(c); racine.appendChild(c); marques.push(null);
    }
    ctx.zone.appendChild(racine); var ouvre = grand('grand ouvrir', 'Ouvrir ce coffre', '', ouvrir); ctx.outil.appendChild(ouvre);
    ctx.mesure(function (W, H) { var debout = W < 620 && H > W; racine.classList.toggle('debout', debout); return debout ? { cols: 3, rows: n * 1.02, mx: 20, my: 20 + n * 8, max: 120 } : H < 330 ? { cols: n * 1.02, rows: 1.25, mx: 16 + n * 7, my: 60, max: 180 } : { cols: n * 1.1, rows: 1.75, mx: 30 + n * 14, my: 20, max: 250 }; });
    function dessine() { cols.forEach(function (c, i) { c.classList.toggle('suppose', i === suppose); Array.prototype.forEach.call(c.querySelectorAll('.marqueVF'), function (q) { q.setAttribute('aria-pressed', marques[i] === (q.dataset.m === 'vrai') ? 'true' : 'false'); q.disabled = suppose < 0; }); }); ouvre.disabled = suppose < 0; }
    dessine();
    function marquer(i, v) {
      if (ctx.fini() || suppose < 0) return; son.reveil(); ctx.calme(); var vrai = A.dit(p.dits[i], i, suppose);
      if (v !== vrai) { secoue(cols[i].querySelector('.pancarte')); dis('Tu supposes que le trésor est dans le coffre ' + coul(suppose) + '. Alors cette étiquette, « ' + texte(p.dits[i]) + ' », dit ' + (vrai ? 'vrai.' : 'faux.')); marques[i] = vrai; dessine(); }
      else { marques[i] = v; son.clic(); dessine(); }
      if (marques.every(function (m) { return m !== null; })) { var nb = A.nbVraies(p, suppose); ctx.note('Si le trésor est dans le coffre ' + coul(suppose) + ', ' + compte(nb) + '. ' + (nb === p.vraies ? 'C’est bien ce qu’il faut !' : 'Il en faut ' + p.vraies + ' : ça ne colle pas. Essaie un autre coffre.')); if (nb === p.vraies) ctx.montre(ouvre, 'montre'); }
    }
    function compte(nb) { return nb === 0 ? 'aucune étiquette ne dit vrai' : nb === 1 ? 'une seule étiquette dit vrai' : nb + ' étiquettes disent vrai'; }
    function ouvrir() {
      if (ctx.fini() || suppose < 0) return; ctx.calme(); if (suppose === p.sol) { cols[suppose].classList.add('ouvert'); ctx.gagne(); return; }
      var nb = A.nbVraies(p, suppose); cols[p.sol].classList.add('ouvert'); cols[suppose].classList.add('rate'); ouvre.disabled = true;
      ctx.faute('Vide ! Avec le trésor dans le coffre ' + coul(suppose) + ', ' + compte(nb) + ', et il en faut ' + p.vraies + '. Il était dans le coffre ' + coul(p.sol) + '.', { fin: true });
    }
    ctx.poseur({ sansChoixCase: true, poser: function () {}, toucher: function (c) { suppose = +c.dataset.i; marques = marques.map(function () { return null; }); son.prend(); dessine(); ctx.note('On suppose que le trésor est dans le coffre ' + coul(suppose) + '. Lis chaque étiquette : dirait-elle vrai, ou faux ?'); return true; } });
    function indice() {
      if (suppose < 0) { ctx.montre(cols[0].querySelector('.coffre'), 'montre'); ctx.note('Commence par un coffre, n’importe lequel : touche-le, et fais comme si le trésor y était. Ensuite, regarde quelles étiquettes disent vrai.'); return; }
      var i = marques.indexOf(null); if (i >= 0) { ctx.montre(cols[i].querySelector('.pancarte'), 'montre'); ctx.note('Le trésor serait dans le coffre ' + coul(suppose) + '. Lis cette étiquette : « ' + texte(p.dits[i]) + ' » Vrai ou faux ?'); return; }
      var nb = A.nbVraies(p, suppose); ctx.note('Ici, ' + compte(nb) + '. Il en faut ' + p.vraies + ' : ' + (nb === p.vraies ? 'tu peux ouvrir.' : 'ce n’est pas ce coffre. Supposes-en un autre.'));
    }
    return { p: p, indice: indice, consigne: 'Un trésor est caché dans un coffre. ' + (p.vraies === 1 ? 'Une seule étiquette dit vrai.' : p.vraies + ' étiquettes disent vrai, pas une de plus.') + ' Touche un coffre pour supposer que le trésor est dedans, puis vérifie.',
      bilan: 'À retenir : on suppose, on regarde si tout colle, et si ça ne colle pas, c’est que c’était faux.' };
  };

  // =====================================================================================================
  // FIGURES THAT GROW: build the next one, then foresee a far one
  // =====================================================================================================
  types.grandit = function (niv, reglage, manche) {
    var bas = window.innerHeight < 520 && window.innerWidth > window.innerHeight, p = L.creer(niv, manche, hasard, bas), pose = {}, phase = 1, saisie = '', racine = el('div', 'grandit'), figs = el('div', 'figures'), champ = el('div', 'chantier'), cases = [], i, x, y, nb = p.nombres, hm = Math.max.apply(0, p.figs.map(function (f) { return A.boite(f).h; })), fini = false;
    // small drawing of a figure: what is new since the one before is darker
    function dessin(f, avant) { var b = A.boite(f), T = 20, W = Math.max(b.w, 3), s = ''; f.forEach(function (q) { s += '<rect x="' + ((q[0] - b.x + (W - b.w) / 2) * T + 1.5) + '" y="' + ((q[1] - b.y + hm - b.h) * T + 1.5) + '" width="' + (T - 3) + '" height="' + (T - 3) + '" rx="4"/>'; }); return '<svg viewBox="0 0 ' + W * T + ' ' + hm * T + '" style="--w:' + W + ';--h:' + hm + '" aria-hidden="true">' + s + '</svg>'; }
    p.figs.forEach(function (f, i) { figs.appendChild(el('span', 'figure', dessin(f) + '<small>' + (i + 1) + '</small><b class="nb">' + nb[i] + '</b>')); });
    champ.style.setProperty('--n', p.w); for (y = 0; y < p.h; y++) for (x = 0; x < p.w; x++) { var b = bouton('carreau cible', '', 'Carreau ' + (x + 1) + ', ' + (y + 1)); b.dataset.x = x; b.dataset.y = y; cases.push(b); champ.appendChild(b); }
    racine.appendChild(figs); racine.appendChild(champ); ctx.zone.appendChild(racine);
    var valide = grand('grand valider', COCHE, 'J’ai fini', juger); ctx.outil.appendChild(valide);
    ctx.mesure(function (W, H) {
      var large = W > H * 1.1, lf = p.figs.reduce(function (s, f) { return s + Math.max(3, A.boite(f).w); }, 0), t; racine.classList.toggle('large', large);
      if (bas) { t = Math.min((W - 76 - lf * 10 - p.w * 4 - (phase === 2 ? 70 : 0)) / p.w, (H - 30 - p.h * 4) / p.h, 92); } else if (large) { t = Math.min((W - 90 - p.w * 4) / (p.w + lf * 0.55 + 1), (H - 40 - p.h * 4) / p.h, 92); } else t = Math.min((W - 30 - p.w * 4) / p.w, (H - 110 - (phase === 2 ? 90 : 0) - p.h * 4) / (p.h + hm * 0.5), 92);
      var g = bas ? 10 : large ? t * 0.55 : Math.min(t * 0.5, (W - 70) / lf); racine.style.setProperty('--g', Math.max(7, Math.floor(g)) + 'px'); return { cols: 1, rows: 1, mx: W - Math.floor(t), my: H - Math.floor(t), max: 92, pieces: 6, parLigne: phase === 2 ? 6 : 0, pmax: phase === 2 ? 66 : 84 };
    });
    function cles() { return Object.keys(pose).map(function (k) { return k.split(',').map(Number); }); }
    function ajoute() { var d = []; for (var i = 1; i < 4; i++) d.push(nb[i] - nb[i - 1]); return d; }
    function regle() {                       // what one sees in the counts
      var d = ajoute(); racine.classList.add('compte'); return 'Compte les carreaux : ' + nb.slice(0, 3).join(', ') + '. ' + (d[0] === d[1] ? 'On en ajoute ' + d[0] + ' à chaque fois.' : 'On en ajoute ' + d[0] + ', puis ' + d[1] + ' : la prochaine fois, ce sera ' + d[2] + '.');
    }
    function juger() {
      if (fini || ctx.fini() || phase !== 1) return; ctx.calme(); var c = cles(), n = c.length; if (!n) { ctx.note('Touche les cases pour poser des carreaux.'); return; }
      if (A.forme(c) === A.forme(p.but)) { cases.forEach(function (b) { b.classList.remove('cible'); b.disabled = true; }); son.manche(); if (!p.rang) { fini = true; racine.classList.add('compte'); mod.bilan = tendre() ? 'À chaque fois, la figure grandit de la même façon.' : regle() + ' À retenir : regarde toujours ce qui s’ajoute.'; ctx.gagne(); return; } suiteRang(); return; }
      if (n !== nb[3]) dis(regle() + ' Il en faut donc ' + nb[3] + ', et tu en as posé ' + n + '.'); else dis('Tu as posé le bon nombre de carreaux. Regarde maintenant où les nouveaux se posent, d’une figure à la suivante.');
    }
    function suiteRang() {
      phase = 2; valide.remove(); racine.classList.add('compte'); var cl = el('div', 'clavier'); cl.style.setProperty('--cl', 6); champ.classList.add('fait');
      ['1', '2', '3', '4', '5', '⌫', '6', '7', '8', '9', '0', 'ok'].forEach(function (k) { var b = bouton('touche' + (k === 'ok' ? ' valider' : k === '⌫' ? ' effacer' : ''), k === 'ok' ? COCHE : k, k === 'ok' ? 'Valider ma réponse' : k === '⌫' ? 'Effacer' : k); b.dataset.k = k; b.addEventListener('click', function () { son.reveil(); frappe(k); }); cl.appendChild(b); });
      ctx.pieces.appendChild(cl); rep = el('span', 'loin', '<small>figure ' + p.rang + '</small><b>?</b>'); racine.appendChild(rep); ctx.bulle('Bien construit ! Et la figure numéro ' + p.rang + ', combien de carreaux aurait-elle ? Trouve sans la dessiner.', 'bravo'); ctx.ajuster();
    }
    var rep = null;
    function raison() {
      var n = p.rang, t = p.total, d = nb[1] - nb[0];
      switch (p.figure) { case 'carre': return 'Chaque figure est un carré : ' + n + ' rangées de ' + n + ', donc ' + n + ' × ' + n + ' = ' + t + '.'; case 'rectangle': return 'Chaque figure est un rectangle : ' + n + ' rangées de ' + (n + 1) + ', donc ' + n + ' × ' + (n + 1) + ' = ' + t + '.';
        case 'escalier': return 'Deux escaliers pareils font un rectangle de ' + n + ' × ' + (n + 1) + ' = ' + n * (n + 1) + ' carreaux. Un seul, c’est la moitié : ' + t + '.';
        default: return 'On part de ' + nb[0] + ' et on ajoute ' + d + ', ' + (n - 1) + ' fois : ' + nb[0] + ' + ' + (n - 1) + ' × ' + d + ' = ' + t + '.'; }
    }
    function frappe(k) {
      if (fini || ctx.fini()) return; ctx.calme(); if (k === 'ok') { if (!saisie) return; fini = true; if (+saisie === p.total) { mod.bilan = raison(); ctx.gagne(); } else { rep.lastChild.textContent = p.total; rep.classList.add('revele'); ctx.faute(raison(), { fin: true }); } return; }
      if (k === '⌫') saisie = saisie.slice(0, -1); else if (saisie.length < 3) saisie += k; son.clic(); rep.lastChild.textContent = saisie || '?';
    }
    function clef(ev) { if (phase !== 2) return; if (/^[0-9]$/.test(ev.key)) frappe(ev.key); else if (ev.key === 'Backspace') frappe('⌫'); else if (ev.key === 'Enter') frappe('ok'); }
    window.addEventListener('keydown', clef);
    ctx.poseur({ sansChoixCase: true, poser: function () {}, toucher: function (c) { if (fini || phase !== 1) return true; var k = c.dataset.x + ',' + c.dataset.y; if (pose[k]) { delete pose[k]; son.ote(); } else { pose[k] = 1; son.pose(); } c.classList.toggle('plein', !!pose[k]); return true; } });
    function indice() {
      if (phase === 2) { var n = p.rang, f = p.figure; ctx.note(f === 'carre' || f === 'rectangle' ? 'Compte les rangées et les colonnes de chaque figure. Combien y en aura-t-il dans la figure ' + n + ' ?' : f === 'escalier' ? 'Imagine deux escaliers pareils, l’un retourné contre l’autre : ils font un rectangle. De combien sur combien ?' : 'De la figure 1 à la figure ' + n + ', combien de fois ajoute-t-on ' + (nb[1] - nb[0]) + ' carreaux ?'); return; }
      Array.prototype.forEach.call(figs.children, function (e) { ctx.montre(e, 'montre'); }); ctx.note(regle() + ' Refais d’abord la dernière figure, puis ajoute ce qu’il faut.');
    }
    var mod = { p: p, indice: indice, etat: function () { return { phase: phase }; }, detruire: function () { window.removeEventListener('keydown', clef); },
      consigne: tendre() ? 'Regarde : ça grandit ! Construis celle qui vient après. Touche les cases, puis le bouton bleu.' : 'Observe comment la figure grandit, puis construis la figure numéro 4. Touche les cases, puis valide.' };
    return mod;
  };
  return types;
};
