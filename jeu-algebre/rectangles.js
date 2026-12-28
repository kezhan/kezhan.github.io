/* Les rectangles : couper, recouvrir (développer), ranger (factoriser), et le carré de x. x a toujours la même longueur dessinée, mais on ne la compte pas : c'est un nombre inconnu. */
(function () {
  'use strict';
  var A = window.Algebre, D = window.Dessins, F = window.Ateliers, U = 22, X = 88, pl = F.pl;
  function barre(x, y, l, h, vide) { return D.r(x + 1, y + 1, l - 2, h - 2, 4, vide ? 'rgba(255,255,255,.55)' : 'url(#barre)', vide ? ' stroke="#2aa876" stroke-width="2" stroke-dasharray="5 4"' : D.S2) + (vide ? '' : D.t(x + l / 2, y + h / 2 + (h > 40 ? 5 : 6), 'x', 16, '#0c3b29')); }
  function carre(x, y, vide, trop) { return D.r(x + 1, y + 1, U - 2, U - 2, 4, vide ? 'rgba(255,255,255,.55)' : trop ? '#ff9b8a' : 'url(#carre)', vide ? ' stroke="#e09a10" stroke-width="2" stroke-dasharray="4 3"' : D.S2); }
  function cote(x1, y1, x2, y2, t, dx, dy) { return D.p('M' + x1 + ' ' + y1 + 'L' + x2 + ' ' + y2, 'none', ' stroke="#6b41c4" stroke-width="3" stroke-linecap="round"') + D.t((x1 + x2) / 2 + dx, (y1 + y2) / 2 + dy, t, 19, '#6b41c4'); }
  // un dessin de taille l × h, centré et mis à l'échelle dans la scène de 360 × 240
  function cadre(s, l, h, max) { var k = Math.min(318 / l, 188 / h, max || 1.7); return D.fond(240, 214) + D.r(12, 10, 336, 220, 18, '#fffdf6', ' stroke="#e9b987" stroke-width="5"') + '<g transform="translate(' + (180 - l * k / 2).toFixed(1) + ' ' + (122 - h * k / 2).toFixed(1) + ') scale(' + k.toFixed(3) + ')">' + s + '</g>'; }
  function lx(m) { return (m > 1 ? m : '') + 'x'; }

  F.couper = function (e, Z) {
    var c = Math.max(2, Math.round(e.n / 2) - 1), fait = false, fautes = 0, Q = 20;
    function voir() {
      var s = '', i, j, g = fait ? 16 : 0; for (i = 0; i < e.k; i++) for (j = 0; j < e.n; j++) s += D.r(j * Q + (j >= c ? g : 0) + 1, i * Q + 1, Q - 2, Q - 2, 4, j < c ? 'url(#barre)' : 'url(#carre)', D.S2);
      s += cote(-8, 2, -8, e.k * Q - 2, e.k, -13, 6) + cote(2, -8, c * Q - 2, -8, c, 0, -6) + cote(c * Q + g + 2, -8, e.n * Q + g - 2, -8, e.n - c, 0, -6) + (fait ? '' : D.p('M' + c * Q + ' -24V' + (e.k * Q + 10), 'none', ' stroke="#e0527e" stroke-width="4" stroke-dasharray="8 5"'));
      Z.scene(cadre('<g transform="translate(28 30)">' + s + '</g>', e.n * Q + g + 36, e.k * Q + 42, 1.5), 360, 240); Z.cahier([{ t: e.k + ' × ' + e.n + ' = ' + e.k + ' × ' + c + ' + ' + e.k + ' × ' + (e.n - c), grand: 1 }]);
    }
    function couper() {
      if (fait) return; fait = true; Z.bruit('part'); voir(); var a = e.k * c, b = e.k * (e.n - c), v = a + b, f = [e.k * c + (e.n - c), v + 10, v - e.k, v + e.k].filter(function (x, i, l) { return x !== v && x > 0 && l.indexOf(x) === i; }).slice(0, 2);
      Z.vider(); Z.reponses([v].concat(f), v, function (juste, x) { if (juste) return Z.gagne({ net: !fautes, lignes: [{ t: e.k + ' × ' + e.n + ' = ' + a + ' + ' + b + ' = ' + v, ok: 1 }], dit: 'Oui ! ' + a + ' plus ' + b + ', cela fait ' + v + '.' }); fautes++; Z.bruit('non'); Z.dire(x === e.k * c + (e.n - c) ? 'Attention : le morceau jaune a aussi ' + e.k + ' rangées, pas une seule.' : 'Pas tout à fait. Le vert vaut ' + a + ', le jaune vaut ' + b + '. Ajoute-les.', 'doute'); });
      Z.dire('Deux morceaux ! Le vert, c’est ' + e.k + ' fois ' + c + '. Le jaune, ' + e.k + ' fois ' + (e.n - c) + '. Combien en tout ?');
    }
    voir(); Z.rang([Z.curseur({ nom: 'Où couper ?', v: c, min: 1, max: e.n - 1, f: function (v) { c = v; voir(); } }), Z.bouton('Couper ici', 'un couper', couper)], 'coupe');
    return { dit: 'Combien de carreaux en tout ? Glisse les ciseaux et coupe là où c’est facile à compter.', aide: function () { fautes++; return fait ? 'Compte le vert, compte le jaune, puis ajoute les deux.' : 'Essaie de couper à dix : multiplier par dix, c’est facile.'; }, etat: function () { return { v: e.k * e.n, fait: fait }; } };
  };

  F.developper = function (e, Z) {
    var vif = e.rang === 0, b = 0, u = 0, pose = vif, fautes = 0, L = e.m * X + e.a * U, NB = e.k * e.m, NU = e.k * e.a, fini = false;
    function voir() {
      var s = '', i, j, n = 0, q = pose ? b : 0, w = pose ? u : 0; for (i = 0; i < e.k; i++) for (j = 0; j < e.m; j++) s += barre(j * X, i * U, X, U, n++ >= q); n = 0; for (i = 0; i < e.k; i++) for (j = 0; j < e.a; j++) s += carre(e.m * X + j * U, i * U, n++ >= w);
      var tb = Math.max(0, q - NB), tu = Math.max(0, w - NU), H = e.k * U; for (i = 0; i < Math.min(tu, 8); i++) s += carre(e.m * X + (i % 4) * U, H + 12 + Math.floor(i / 4) * U, false, true); for (i = 0; i < Math.min(tb, 2); i++) s += '<g opacity=".7">' + barre(0, H + 12 + i * U, X, U) + '</g>';
      s += cote(-8, 2, -8, H - 2, e.k, -13, 6) + cote(2, -8, e.m * X - 2, -8, lx(e.m), 0, -6) + cote(e.m * X + 2, -8, L - 2, -8, e.a, 0, -6);
      Z.scene(cadre('<g transform="translate(28 30)">' + s + '</g>', L + 36, H + (tu > 4 ? 90 : tb || tu ? 66 : 42), 1.7), 360, 240); Z.cahier([{ t: gauche() + ' = ' + (b || u ? [b ? lx(b) : '', u || ''].filter(Boolean).join(' + ') : '…'), grand: 1 }]);
    }
    function gauche() { return e.k + ' × (' + lx(e.m) + ' + ' + e.a + ')'; }
    function juger() {
      if (fini) return; pose = true; voir(); if (b === NB && u === NU) { fini = true; var x = 10; return Z.bientot(vif ? 500 : 250, function () { Z.gagne({ net: fautes < 1, lignes: [{ t: gauche() + ' = ' + lx(NB) + ' + ' + NU, ok: 1 }], dit: 'Tout est couvert ! ' + A.lire(gauche() + ' = ' + lx(NB) + ' + ' + NU) + '. Essaie avec x égale 10 : ' + e.k * (e.m * x + e.a) + ' des deux côtés.' }); }); }
      if (vif) return; fautes++; Z.bruit('non'); Z.dire(b === NB && u === e.a ? 'Il y a des trous ! Les ' + e.a + ' carrés sont dans la première rangée seulement. Il y a ' + e.k + ' rangées.' : b > NB || u > NU ? 'Il y a des morceaux de trop : ils dépassent du rectangle.' : 'Il reste des trous. Compte les morceaux d’une rangée, puis les rangées.', 'doute');
    }
    function change() { if (vif) { voir(); Z.bruit('pose'); juger(); } else { pose = false; voir(); } }
    voir(); var r = [Z.compteur({ nom: 'Barres x', v: 0, min: 0, max: 20, img: 'barre', f: function (v) { if (fini) return; b = v; change(); } }), Z.compteur({ nom: 'Petits carrés', v: 0, min: 0, max: 40, img: 'carre', f: function (v) { if (fini) return; u = v; change(); } })]; Z.rang(r, 'morceaux'); if (!vif) Z.rang([Z.bouton('Recouvrir', 'un recouvrir', function () { Z.bruit('pose'); juger(); })], 'valider');
    return { dit: vif ? 'Recouvre tout le rectangle, avec des barres vertes et des petits carrés jaunes.' : 'Devine d’abord : combien de barres, et combien de petits carrés pour tout recouvrir ? Puis touche Recouvrir.', aide: function () { fautes++; return 'Dans une rangée, il y a ' + pl(e.m, 'barre') + ' et ' + pl(e.a, 'carré') + '. Il y a ' + e.k + ' rangées.'; }, etat: function () { return { b: NB, u: NU, vif: vif, vb: b, vu: u }; } };
  };

  F.factoriser = function (e, Z) {
    var r = 1, fautes = 0, fini = false;
    function voir() {
      var pb = Math.floor(e.p / r), pu = Math.floor(e.q / r), rb = e.p - pb * r, ru = e.q - pu * r, s = '', i, j, L = Math.max(pb * X + pu * U, U), H = r * U; for (i = 0; i < r; i++) { for (j = 0; j < pb; j++) s += barre(j * X, i * U, X, U); for (j = 0; j < pu; j++) s += carre(pb * X + j * U, i * U); }
      for (i = 0; i < rb; i++) s += '<g opacity=".85">' + barre(i * X, H + 14, X, U) + '</g>'; for (i = 0; i < ru; i++) s += carre(rb * X + i * U, H + 14, false, true); if (rb || ru) s += D.t(L / 2, H + 58, 'il en reste', 15, '#b8322a');
      var juste = !rb && !ru; s += cote(-8, 2, -8, H - 2, r, -13, 6); if (juste) s += (pb ? cote(2, -8, pb * X - 2, -8, lx(pb), 0, -6) : '') + (pu ? cote(pb * X + 2, -8, L - 2, -8, pu, 0, -6) : '');
      L = Math.max(L, rb * X + ru * U); Z.scene(cadre('<g transform="translate(28 30)">' + s + '</g>', L + 36, H + (juste ? 42 : 96), 1.5), 360, 240); Z.cahier([{ t: gauche() + ' = ' + (juste ? r + ' × (' + lx(pb) + ' + ' + pu + ')' : '…'), grand: 1 }]); return juste;
    }
    function gauche() { return lx(e.p) + ' + ' + e.q; }
    function juger() {
      if (fini) return; if (r === e.r) { fini = true; var t = gauche() + ' = ' + r + ' × (' + lx(e.p / r) + ' + ' + e.q / r + ')'; return Z.gagne({ net: fautes < 2, lignes: [{ t: t, ok: 1 }], dit: 'Un beau rectangle, avec le plus de rangées possible ! ' + A.lire(t) + '.' }); }
      fautes++; Z.bruit('non'); Z.dire(r === 1 ? 'Une seule rangée, cela marche toujours. Essaie d’en faire plus !' : e.p % r || e.q % r ? 'Il reste des morceaux à côté : ce n’est pas un rectangle.' : 'Oui, c’est un rectangle ! Mais on peut faire encore plus de rangées.', 'doute');
    }
    voir(); Z.rang([Z.compteur({ nom: 'Rangées', v: 1, min: 1, max: 8, f: function (v) { if (fini) return; r = v; Z.bruit('pose'); voir(); } }), Z.bouton('C’est mon rectangle', 'un valider', juger)], 'morceaux');
    return { dit: 'Range tous les morceaux en rectangle, avec le plus de rangées pareilles que tu peux.', aide: function () { fautes++; return 'Il y a ' + pl(e.p, 'barre') + ' et ' + pl(e.q, 'carré') + '. Cherche un nombre qui partage les deux sans reste.'; }, etat: function () { return { r: e.r, v: r }; } };
  };

  /* x² + des barres + un coin. a : barres à droite, b : barres en bas, coin : carrés posés dans le coin (b rangées de a) */
  function grandCarre(a, b, coin, nb) {
    var s = D.r(1, 1, X - 2, X - 2, 6, 'url(#grand)', D.S2) + D.t(X / 2, X / 2 + 10, 'x²', 30, '#fff'), i, j, n = 0, L = X + a * U, H = X + b * U; if (nb === undefined) nb = a + b;
    for (i = 0; i < a; i++) s += n++ < nb ? '<g transform="translate(' + (X + i * U) + ' 0)">' + barre(0, 0, U, X) + '</g>' : barre(X + i * U, 0, U, X, true); for (i = 0; i < b; i++) s += barre(0, X + i * U, X, U, n++ >= nb); n = 0; for (i = 0; i < b; i++) for (j = 0; j < a; j++) s += carre(X + j * U, X + i * U, n++ >= coin);
    for (i = 0; i < Math.min(12, coin - a * b); i++) s += carre(L + 10 + (i % 3) * U, X + Math.floor(i / 3) * U, false, true); for (i = 0; i < Math.min(3, nb - a - b); i++) s += '<g opacity=".7">' + barre(L + 10 + i * U, 0, U, X) + '</g>'; var w = coin > a * b || nb > a + b ? 82 : 0;
    s += cote(2, -8, X - 2, -8, 'x', 0, -6) + cote(-8, 2, -8, X - 2, 'x', -13, 6) + (a ? cote(X + 2, -8, L - 2, -8, a, 0, -6) : '') + (b ? cote(-8, X + 2, -8, H - 2, b, -13, 6) : ''); return cadre('<g transform="translate(28 30)">' + s + '</g>', L + w + 36, H + 42, 1.3);
  }
  F.carre = function (e, Z) {
    var b = 0, u = 0, pose = false, fautes = 0, fini = false, G = '(x + ' + e.a + ') × (x + ' + e.b + ')', NB = e.a + e.b, NU = e.a * e.b;
    function voir() { Z.scene(grandCarre(e.a, e.b, pose ? u : 0, pose ? b : 0), 360, 240); Z.cahier([{ t: G + ' = x²' + (b ? ' + ' + lx(b) : '') + (u ? ' + ' + u : '') + (b || u ? '' : ' + …'), grand: 1 }]); }
    function juger() {
      if (fini) return; pose = true; voir(); if (b === NB && u === NU) { fini = true; return Z.gagne({ net: !fautes, lignes: [{ t: G + ' = x² + ' + lx(NB) + ' + ' + NU, ok: 1 }], dit: 'Tout est couvert ! ' + A.lire(G + ' = x² + ' + lx(NB) + ' + ' + NU) + '.' }); }
      fautes++; Z.bruit('non'); Z.dire(b !== NB ? (b > NB ? 'Il y a trop de barres.' : 'Il manque des barres.') + ' Il y en a ' + e.a + ' à droite, et ' + e.b + ' en bas.' : u === NB ? 'Dans le coin, il y a ' + e.b + ' rangées de ' + e.a + ' : cela se multiplie.' : (u > NU ? 'Il y a trop de petits carrés.' : 'Il reste des trous dans le coin.') + ' Compte ses rangées.', 'doute');
    }
    voir(); Z.rang([Z.compteur({ nom: 'Barres x', v: 0, min: 0, max: 20, img: 'barre', f: function (v) { if (fini) return; b = v; pose = false; voir(); } }), Z.compteur({ nom: 'Petits carrés', v: 0, min: 0, max: 40, img: 'carre', f: function (v) { if (fini) return; u = v; pose = false; voir(); } })], 'morceaux'); Z.rang([Z.bouton('Recouvrir', 'un recouvrir', function () { Z.bruit('pose'); juger(); })], 'valider');
    return { dit: 'Le grand carré violet est posé. Combien de barres, et combien de petits carrés pour finir ?', aide: function () { fautes++; return 'Barres : ' + e.a + ' à droite et ' + e.b + ' en bas. Le coin a ' + e.b + ' rangées de ' + e.a + ' carrés.'; }, etat: function () { return { b: NB, u: NU }; } };
  };
  F.decarre = function (e, Z) {
    var a = 0, fautes = 0, fini = false, G = 'x² + ' + lx(e.s) + ' + ' + e.p;
    function voir() { Z.scene(grandCarre(a, e.s - a, e.p), 360, 240); var j = a * (e.s - a) === e.p; Z.cahier([{ t: G + ' = ' + (j ? '(x + ' + a + ') × (x + ' + (e.s - a) + ')' : '…'), grand: 1 }]); }
    function juger() {
      if (fini) return; var k = a * (e.s - a); if (k === e.p) { fini = true; var t = G + ' = (x + ' + a + ') × (x + ' + (e.s - a) + ')'; return Z.gagne({ net: fautes < 2, lignes: [{ t: t, ok: 1 }], dit: 'Un rectangle parfait ! ' + A.lire(t) + '.' }); }
      fautes++; Z.bruit('non'); Z.dire(k > e.p ? 'Il y a des trous dans le coin : il est trop grand pour ' + pl(e.p, 'carré') + '.' : 'Des carrés dépassent : le coin est trop petit pour ' + pl(e.p, 'carré') + '.', 'doute');
    }
    voir(); Z.rang([Z.compteur({ nom: 'Barres à droite', v: 0, min: 0, max: e.s, f: function (v) { if (fini) return; a = v; Z.bruit('pose'); voir(); } }), Z.bouton('C’est mon rectangle', 'un valider', juger)], 'morceaux');
    return { dit: 'Fais passer des barres à droite, jusqu’à ce que les petits carrés remplissent juste le coin.', aide: function () { fautes++; return 'Cherche deux nombres qui font ' + e.s + ' quand on les ajoute, et ' + e.p + ' quand on les multiplie.'; }, etat: function () { for (var i = 0; i <= e.s; i++) if (i * (e.s - i) === e.p) return { a: i, v: a }; } };
  };
})();
