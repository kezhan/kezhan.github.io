/* La machine à nombres : trouver sa règle, la faire marcher à l'envers, dessiner sa règle. */
(function () {
  'use strict';
  var A = window.Algebre, D = window.Dessins, F = window.Ateliers;
  function nb(v) { return String(v).replace('-', '−'); }
  function corps(m1, m2) { return D.fond(240, 200) + '<ellipse cx="180" cy="214" rx="120" ry="9" fill="rgba(59,42,74,.2)"/>' + D.p('M44 44h84l-22 34v18H66V78z', 'url(#lait)', D.S) + D.p('M286 150h50q12 0 12 14v28h-28v-14h-34z', 'url(#lait)', D.S) + D.r(38, 90, 254, 112, 22, 'url(#mach)', D.S) + D.r(50, 100, 230, 12, 6, 'rgba(255,255,255,.35)') + D.r(58, 200, 26, 14, 4, '#3b2a4a') + D.r(246, 200, 26, 14, 4, '#3b2a4a') + (m2 ? D.r(62, 124, 92, 58, 12, '#fffdf6', D.S) + D.r(178, 124, 92, 58, 12, '#fffdf6', D.S) + D.p('M156 153h18m-7-6l7 6-7 6', 'none', D.S) + D.t(108, 165, m1, 34) + D.t(224, 165, m2, 34) : D.r(88, 122, 156, 62, 14, '#fffdf6', D.S) + D.t(166, 168, m1, 44, '#6b41c4')) + D.roue(38, 176, 14, '#ffdf7a') + D.roue(292, 116, 12, '#ff8a5c', 'roue inverse'); }

  F.regle = function (e, Z) {
    var vus = [], v = e.un ? { s: '+', n: 1 } : { a: 1, b: 0 }, essais = 0, aides = 0, fini = false, tests = e.un ? [1, 2, 5, 10] : [0, 1, 2, 5];
    function moi() { return e.un ? [[v.s, v.n]] : A.regle(v.a, v.b); }
    function ecrit() { return e.un ? 'x ' + v.s + ' ' + v.n : (v.a === 1 ? 'x' : v.a + ' × x') + (v.b ? v.b > 0 ? ' + ' + v.b : ' − ' + -v.b : ''); }
    function voir(comp) { Z.cahier([{ t: 'Ma règle : ' + ecrit().replace(/x/g, '●'), grand: 1 }].concat([{ couples: vus.slice(-6).map(function (x) { return [x, A.passer(e.e, x), comp ? A.passer(moi(), x) : null]; }) }])); }
    function envoyer(x) {
      if (fini) return; var y = A.passer(e.e, x); vus = vus.filter(function (q) { return q !== x; }).concat([x]); Z.bruit('machine');
      Z.remplir('.jetons', D.jeton(86, 28, x, 'entre') + D.jeton(334, 208, y, 'sort', '#8ee0b8')); voir(); Z.bientot(650, function () { Z.dire(nb(x) + ' entre, ' + nb(y).replace('−', 'moins ') + ' sort.'); });
    }
    function comparer() {
      if (fini) return; var faux = tests.filter(function (x) { return A.passer(moi(), x) !== A.passer(e.e, x); }); essais++; if (!faux.length) { fini = true; var t = e.un ? 'x ' + v.s + ' ' + v.n : ecrit(); return Z.gagne({ net: essais < 3 && !aides, lignes: [{ t: 'f(x) = ' + (e.un && v.s === '×' ? v.n + 'x' : t.replace(' × x', 'x')), ok: 1 }], dit: 'Oui ! Ta machine fait toujours pareil. ' + (e.un ? v.s === '+' ? 'Elle ajoute ' + v.n + '.' : 'Elle multiplie par ' + v.n + '.' : 'Elle multiplie par ' + v.a + (v.b ? v.b > 0 ? ', puis ajoute ' + v.b : ', puis enlève ' + -v.b : '') + '.') }); }
      var x = faux[0]; vus = vus.filter(function (q) { return q !== x; }).concat([x]); Z.bruit('non'); voir(true); Z.dire('Pas encore : avec ' + x + ', la machine donne ' + nb(A.passer(e.e, x)).replace('−', 'moins ') + ', et ta règle donne ' + nb(A.passer(moi(), x)).replace('−', 'moins ') + '.', 'doute');
    }
    Z.scene(corps('?') + '<g class="jetons"></g>', 360, 240); voir(); Z.rang([0, 1, 2, 3, 5, 10].map(function (x) { return Z.bouton(String(x), 'petit jeton jeton-' + x, function () { envoyer(x); }, 'Mettre ' + x + ' dans la machine'); }), 'jetonsr');
    Z.rang((e.un ? [Z.choix([['+', '+'], ['×', '×']], v.s, function (s) { v.s = s; voir(); }), Z.compteur({ nom: 'Nombre', signe: ' ', v: 1, min: 1, max: 12, f: function (n) { v.n = n; voir(); } })] : [Z.compteur({ nom: 'Fois', signe: '×', v: 1, min: 1, max: 9, f: function (n) { v.a = n; voir(); } }), Z.compteur({ nom: 'Plus ou moins', signe: '+', v: 0, min: -10, max: 10, f: function (n) { v.b = n; voir(); } })]).concat([Z.bouton('Comparer', 'un comparer', comparer)]), 'regles');
    return { dit: 'Mets des nombres dans la machine. Puis règle la tienne pour qu’elle fasse pareil !', aide: function () { aides++; if (e.un) { envoyer(10); return e.e[0][0] === '+' ? 'Avec 10, il sort ' + A.passer(e.e, 10) + '. Elle ajoute toujours le même nombre.' : 'Avec 1, il sort ' + e.e[0][1] + '. Avec 2, le double ! Elle multiplie.'; } return 'Avec 0, il sort ' + nb(e.b).replace('−', 'moins ') + ' : c’est ce qu’elle ajoute à la fin. De 0 à 1, on monte de ' + e.a + ' : c’est le « fois ».'; }, etat: function () { return { e: e.e, a: e.a, b: e.b, un: e.un }; } };
  };

  F.envers = function (e, Z) {
    var fait = [], fautes = 0, bon = e.e.slice().reverse().map(A.inverse), choix = [], fini = false, valeur = e.y, L = function (o) { return o[0] + ' ' + o[1]; };
    bon.concat(e.e).forEach(function (o) { if (choix.indexOf(L(o)) < 0) choix.push(L(o)); }); choix.sort();
    function eq(n) { var t = e.e[0][0] === '×' ? n === 0 ? e.e[0][1] + 'x ' + L(e.e[1]) : e.e[0][1] + 'x' : n === 0 ? '(x ' + L(e.e[0]) + ') × ' + e.e[1][1] : 'x ' + L(e.e[0]); return (n === 2 ? 'x' : t); }
    function lignes() { for (var l = [{ t: eq(0) + ' = ' + e.y }], v = e.y, i = 0; i < fait.length; i++) { v = A.passer([fait[i]], v); l.push({ t: eq(i + 1) + ' = ' + v, n: L(fait[i]) }); } l[l.length - 1].grand = 1; return l; }
    function voir() { Z.scene(corps(L(e.e[0]), L(e.e[1])) + D.jeton(86, 28, fait.length === 2 ? e.x : '?', '', fait.length === 2 ? '#8ee0b8' : '#fff') + (fait.length === 1 ? D.jeton(166, 108, valeur, 'sort') : '') + D.jeton(334, 208, e.y, '', '#ffdf7a'), 360, 240); Z.cahier(lignes()); }
    function prendre(t) {
      if (fini) return; var o = t.split(' '), b = bon[fait.length]; o = [o[0], +o[1]]; if (o[0] === b[0] && o[1] === b[1]) {
        fait.push(o); valeur = A.passer([o], valeur); Z.bruit('machine'); voir(); if (fait.length < 2) return Z.bientot(300, function () { Z.dire('Avant ce geste, le nombre était ' + valeur + '. Encore un étage !', 'bravo'); }); fini = true;
        return Z.bientot(500, function () { Z.gagne({ net: !fautes, dit: 'Le nombre du départ était ' + e.x + ' ! On vérifie : ' + e.x + ' ' + { '×': 'fois ', '+': 'plus ', '−': 'moins ' }[e.e[0][0]] + e.e[0][1] + ', ' + { '×': 'fois ', '+': 'plus ', '−': 'moins ' }[e.e[1][0]] + e.e[1][1] + ', cela fait bien ' + e.y + '.' }); });
      }
      fautes++; Z.bruit('non'); var d = e.e[1 - fait.length], M = { '×': 'multiplier par ', '+': 'ajouter ', '−': 'enlever ' }; Z.dire(fait.length === 0 && o[0] === bon[1][0] && o[1] === bon[1][1] ? 'C’est un bon geste, mais trop tôt ! Défais d’abord le dernier étage de la machine.' : 'On marche à l’envers : pour défaire « ' + M[d[0]] + d[1] + ' », quel est le geste contraire ?', 'doute');
    }
    voir(); Z.rang(choix.map(function (t) { var o = t.split(' '); return Z.bouton(t, 'petit envers', function () { prendre(t); }, { '×': 'Multiplier par ', '÷': 'Diviser par ', '+': 'Ajouter ', '−': 'Enlever ' }[o[0]] + o[1]); }), 'envers');
    return { dit: e.y + ' est sorti de la machine. Quel nombre est entré ? Défais ses gestes, en partant de la fin.', aide: function () { fautes++; var d = e.e[1 - Math.min(1, fait.length)]; return 'Le dernier geste à défaire est ' + L(d).replace('×', 'fois').replace('+', 'plus').replace('−', 'moins') + '. Son contraire est ' + L(A.inverse(d)).replace('÷', 'divisé par').replace('+', 'plus').replace('−', 'moins') + '.'; }, etat: function () { return { bon: bon.map(L), k: fait.length }; } };
  };

  F.graphe = function (e, Z) {
    var a = 0, b = 0, aides = 0, fini = false, x0 = 46, dx = 46, y0 = 184, dy = 11.6, X = function (x) { return x0 + x * dx; }, Y = function (y) { return y0 - y * dy; }, pts = [0, 1, 2, 3, 4, 5, 6].filter(function (x) { var y = e.a * x + e.b; return y >= -3 && y <= 14 && x !== 0; }).filter(function (x, i, l) { return l.length < 5 || i % 2 === 0; }).slice(0, 4);
    function ecrit() { return 'f(x) = ' + (a ? (a === 1 ? '' : a === -1 ? '−' : nb(a)) + 'x' + (b ? b > 0 ? ' + ' + b : ' − ' + -b : '') : nb(b)); }
    function voir() {
      var s = D.fond(240, 214) + D.r(10, 6, 340, 228, 16, '#fffdf6', ' stroke="#e9b987" stroke-width="5"'), i; for (i = 0; i <= 6; i++) s += D.p('M' + X(i) + ' 14V226', 'none', ' stroke="#dcd2ee" stroke-width="1.200"') + (i ? D.t(X(i), Y(0) + 15, i, 13, '#6b5a80') : ''); for (i = -3; i <= 14; i++) s += D.p('M' + X(0) + ' ' + Y(i) + 'H336', 'none', ' stroke="' + (i % 5 ? '#eee8f8' : '#d3c6ea') + '" stroke-width="1.200"') + (i % 5 === 0 && i ? D.t(30, Y(i) + 5, i, 13, '#6b5a80') : '');
      s += D.p('M' + X(0) + ' 12V228M' + X(0) + ' ' + Y(0) + 'H342', 'none', ' stroke="' + D.E + '" stroke-width="2.600"'); s += '<clipPath id="cad"><rect x="' + X(0) + '" y="12" width="296" height="216"/></clipPath><g clip-path="url(#cad)">' + D.p('M' + X(0) + ' ' + Y(b) + 'L' + X(6.5) + ' ' + Y(a * 6.5 + b), 'none', ' stroke="#3f8fe0" stroke-width="5" stroke-linecap="round"') + (a ? D.p('M' + X(0) + ' ' + Y(b) + 'H' + X(1) + 'V' + Y(a + b), 'none', ' stroke="#e0527e" stroke-width="3" stroke-dasharray="6 4"') : '') + '</g>' + (b >= -3 && b <= 14 ? D.c(X(0), Y(b), 7, '#e0527e', D.S2) : '');
      pts.forEach(function (x) { var y = e.a * x + e.b; s += D.c(X(x), Y(y), 9, a * x + b === y ? '#2c9a55' : '#ffb629', D.S) + D.t(X(x) + (x > 5 ? -20 : 19), Y(y) + (e.a > 0 ? 17 : -10), '(' + x + ' ; ' + nb(y) + ')', 12, '#43298a', ' stroke="#fffdf6" stroke-width="3" paint-order="stroke"'); }); Z.scene(s, 360, 240); Z.cahier([{ t: ecrit(), grand: 1 }]);
    }
    function change() { if (fini) return; voir(); Z.bruit('pose'); if (a === e.a && b === e.b) Z.bientot(700, function () { fini = true; Z.gagne({ net: !aides, lignes: [{ t: ecrit(), ok: 1 }], dit: 'La droite passe par tous les points ! ' + A.lire(ecrit()) + '.' }); }); else Z.oublier(); }
    voir(); Z.rang([Z.compteur({ nom: 'La marche', v: 0, min: -4, max: 4, f: function (v) { a = v; change(); } }), Z.compteur({ nom: 'Le départ', v: 0, min: -5, max: 12, f: function (v) { b = v; change(); } })], 'regles');
    return { dit: 'Fais passer la droite par tous les points : règle son départ, et la marche qu’elle monte à chaque pas.', aide: function () { aides++; var p = pts[0], q = pts[1], m = e.a * (q - p); return 'De ' + p + ' à ' + q + ', les points ' + (m > 0 ? 'montent' : 'descendent') + ' de ' + Math.abs(m) + (q - p > 1 ? ', en ' + (q - p) + ' pas' : '') + '. La marche est donc ' + nb(e.a).replace('−', 'moins ') + '.'; }, etat: function () { return { a: e.a, b: e.b, va: a, vb: b }; } };
  };
})();
