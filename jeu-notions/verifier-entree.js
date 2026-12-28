/* L'entrée, contrôlée par verifier.js sans navigateur : les questions des trois mondes, leurs dessins, et l'ordre des pas (jamais un saut de niveau). */
'use strict';
module.exports = function (ok, C, N) {
  require('./entree-donnees.js'); var R = {}, vus = {}; N.niveaux.forEach(function (n, i) { R[n[0]] = i; }); var B = global.Balades, HAUT = [0, 2, 3], BAS = [0, 0, 2]; ok(B.length === 3, 'trois mondes');
  function dit(t, x, max) { ok(typeof t === 'string' && t.length > 1 && t.length <= max && !/[+×÷=\d]| {2}|'/.test(t), x + ' (' + (t || '').length + ') : ' + t); }
  B.forEach(function (m, k) { ok(k ? m.length === 5 && new Set(m.map(function (b) { return b.terre; })).size === 5 : m.length === 4, 'monde ' + k + ' : ses îles'); m.forEach(function (b) {
    ok(/^[a-z]+$/.test(b.id) && !vus[b.id], 'balade ' + b.id); vus[b.id] = 1; dit(b.lien, b.id + ' : le lien', 110); ok(b.pas.length >= 3 && b.pas.length <= 4, b.id + ' : trois ou quatre pas');
    b.pas.forEach(function (p, i) {
      var c = C[p.c], x = b.id + ' ' + (i + 1); ok(c, x + ' : ' + p.c); if (!c) return; ok(!vus['m' + k + p.c], x + ' : déjà vue dans ce monde'); vus['m' + k + p.c] = 1; var r = R[c.niv]; ok(r >= BAS[k] && r <= HAUT[k], x + ' : trop facile ou trop dur, ' + c.niv); if (i) ok(Math.abs(r - R[C[b.pas[i - 1].c].niv]) <= 1, x + ' : un saut de niveau');
      dit(p.q, x + ' : la question', 78); ok(/\?$/.test(p.q), x + ' : une question'); dit(p.fais, x + ' : le geste', 62); ok(/[.!]$/.test(p.fais), x); dit(p.oh, x + ' : la découverte', 135); if (p.avis) { dit(p.avis[0], x, 42); dit(p.avis[1], x, 42); ok(p.avis[0] !== p.avis[1] && (p.avis[2] === 0 || p.avis[2] === 1), x + ' : deux avis'); } else ok(k < 2, x + ' : un avis');
      var A = DessinsNotions[c.dessin](), avant = Object.keys(A.e); Object.keys(p.e || {}).forEach(function (q) { ok(avant.indexOf(q) >= 0, x + ' : ' + q + ' n’existe pas'); A.e[q] = p.e[q]; }); if (p.outils) { p.outils[0].forEach(function (o) { ok(A.curseurs[o], x + ' : curseur ' + o); }); p.outils[1].forEach(function (o) { ok(A.boutons[o], x + ' : bouton ' + o); }); } ok(!p.but(A.e, A.dit(A.e), {}), x + ' : déjà trouvée avant d’avoir touché'); ok(!/NaN|undefined/.test(A.vue(A.e)), x + ' : dessin');
    });
    var d = DessinsNotions[C[b.pas[0].c].dessin](); Object.keys(b.image).forEach(function (q) { ok(q in d.e, b.id + ' : image ' + q); d.e[q] = b.image[q]; }); if (b.vie) { ok(b.vie[0] in d.e, b.id + ' : vie'); [1, 2].forEach(function (i) { d.e[b.vie[0]] = b.vie[i]; ok(!/NaN|undefined/.test(d.vue(d.e)), b.id + ' : image qui bouge'); }); }
  }); });
};
