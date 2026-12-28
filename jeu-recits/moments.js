/* Les moments d'un récit, sans écran : chacun se joue par des touches, comme dans verifier.js. Trois sortes :
 *   choix  : que fais-tu ? Chaque choix a sa suite (la scène change), puis l'on voit ce que raconte le livre. Aucun n'est faux.
 *   coeur  : que veut-il, que ressent-il ? Puis : qu'est-ce qui nous le montre ? Plusieurs réponses peuvent être justes.
 *   geste  : des étapes. ordre : toucher dans l'ordre (ou librement) ; ou : choisir le bon endroit ; mots : choisir un mot ; glisse : un curseur que l'on lâche au bon endroit.
 * L'état donné à la scène : e étape, n touches réussies, v curseur (0 à 1), c choix (-1 : aucun), x dernier endroit, vu ce qui est touché, repos, fini. */
(function (R) {
  'use strict';
  var M = {}, D = R.Dessins;
  function long(t, grand) { return Array.isArray(t) ? t[grand ? 1 : 0] : t; }
  M.cree = function (recit, i, alea, grand) {
    var q = recit.moments[i], s = { e: 0, n: 0, v: 0, c: -1, x: '', vu: {}, repos: 0, fini: false }, m = { id: q.id, sorte: q.sorte, fini: false, s: s, dit: long(q.dit, grand) }, essaye = {}, phase = 0, ordre;
    m.svg = function () { return R.Scenes[recit.id](q.id, s); };
    m.zones = function () { return []; }; m.boutons = function () { return []; }; m.curseur = function () { return null; }; m.regle = function () { return null; };
    function fin(r) { m.fini = s.fini = true; r.bruit = r.bruit || 'juste'; return r; }
    if (q.sorte === 'choix') {
      ordre = D.melange(q.o.map(function (o, k) { return k; }), alea);
      m.boutons = function () { return m.fini ? [] : s.c < 0 ? ordre.map(function (k) { return { id: 'o' + k, nom: q.o[k][0] }; }) : [{ id: 'livre', nom: q.recit ? 'Et dans le conte ?' : 'Et dans le livre ?', un: 1 }, { id: 'autre', nom: 'Essayer autre chose' }]; };
      m.touche = function (id) {
        if (m.fini) return null; if (s.c < 0) { var k = /^o\d$/.test(id) ? +id.slice(1) : -1; if (!q.o[k]) return null; s.c = k; return { bulle: q.o[k][1], bruit: 'papier' }; }
        if (id === 'autre') { s.c = -1; return { bulle: q.q || 'Que fais-tu ?', bruit: 'goutte' }; } if (id !== 'livre') return null;
        var meme = q.juste === s.c; s.c = q.juste; return fin({ bulle: (meme ? 'Comme toi ! ' : '') + long(q.livre, grand) });
      };
      m.suite = function () { return s.c < 0 ? 'o' + ordre[0] : 'livre'; };
    } else if (q.sorte === 'coeur') {
      var l = function () { return phase ? q.preuves : q.o; }; ordre = [q.o, q.preuves].map(function (o) { return D.melange(o.map(function (x, k) { return k; }), alea); });
      m.boutons = function () { return m.fini ? [] : ordre[phase].map(function (k) { return { id: (phase ? 'p' : 'o') + k, nom: l()[k][0], barre: !!essaye[phase + '-' + k] }; }); };
      m.touche = function (id) {
        var k = +id.slice(1), o = id.charAt(0) === (phase ? 'p' : 'o') ? l()[k] : null; if (m.fini || !o) return null; if (!o[1]) { essaye[phase + '-' + k] = 1; return { bulle: o[2], bruit: 'non' }; }
        if (!phase) { phase = 1; return { bulle: o[2] + ' ' + (q.demande || 'Qu’est-ce qui nous le montre ?'), bruit: 'goutte' }; } return fin({ bulle: o[2] + (q.fin ? ' ' + q.fin : '') });
      };
      m.suite = function () { var o = ordre[phase].filter(function (k) { return l()[k][1]; }); return (phase ? 'p' : 'o') + o[0]; };
    } else {
      var E = function () { return q.etapes[s.e]; };
      var passe = function (r) { if (s.e + 1 >= q.etapes.length) return fin(r); s.e++; s.n = 0; s.v = 0; r.bulle += E().dit ? ' ' + long(E().dit, grand) : ''; r.bruit = 'goutte'; if (E().mots) ordre = D.melange(E().mots.map(function (o, k) { return k; }), alea); return r; };
      if (E().mots) ordre = D.melange(E().mots.map(function (o, k) { return k; }), alea);
      m.zones = function () { var t = E(); return m.fini || !t.z ? [] : t.z.filter(function (z) { return !(t.libre && s.vu[z[0]]); }).map(function (z) { return { id: z[0], x: z[1], y: z[2], l: z[3], h: z[4], nom: z[5] }; }); };
      m.boutons = function () { var t = E(); return m.fini || !t.mots ? [] : ordre.filter(function (k) { return !(t.libre && s.vu['m' + k]); }).map(function (k) { return { id: 'm' + k, nom: t.mots[k][0], barre: !!essaye[s.e + '-' + k] }; }); };
      m.curseur = function () { var t = E(); return m.fini || !t.glisse ? null : { min: 0, max: 100, v: Math.round(s.v * 100), nom: t.glisse, dit: t.lit ? t.lit(s.v) : Math.round(s.v * 100) + ' sur 100', sens: t.sens || 'h' }; };
      m.touche = function (id) {
        var t = E(), k, o; if (m.fini) return null;
        if (t.mots) { k = /^m\d+$/.test(id) ? +id.slice(1) : -1; o = t.mots[k]; if (!o || t.libre && s.vu[id]) return null; if (t.libre) { s.vu[id] = 1; s.x = o[1]; s.n++; return s.n >= t.libre ? passe({ bulle: o[2] + (t.ok ? ' ' + t.ok : '') }) : { bulle: o[2], bruit: 'papier' }; } if (!o[1]) { essaye[s.e + '-' + k] = 1; return { bulle: o[2], bruit: 'non' }; } s.x = o[1]; return passe({ bulle: o[2] }); }
        if (!t.z) return null; k = -1; t.z.forEach(function (z, j) { if (z[0] === id) k = j; }); if (k < 0 || t.libre && s.vu[id]) return null;
        if (t.bon !== undefined) { s.x = id; return id === t.bon ? passe({ bulle: t.ok }) : { bulle: t.non[id], bruit: 'non' }; }
        if (!t.libre && t.ordre[s.n] !== id) return { bulle: t.non, bruit: 'non' };
        s.vu[id] = 1; s.x = id; s.n++; s.repos = t.repos ? s.n % 2 : 0; var tot = t.libre || t.ordre.length, d = t.d[Math.min(s.n - 1, t.d.length - 1)]; return s.n >= tot ? passe({ bulle: d }) : { bulle: d, bruit: t.bruit || 'papier' };
      };
      m.regle = function (v, lache) { var t = E(); if (m.fini || !t.glisse) return null; s.v = Math.max(0, Math.min(1, v / 100)); if (!lache) return null; return s.v < t.but[0] ? { bulle: t.peu, bruit: 'non' } : s.v > t.but[1] ? { bulle: t.trop, bruit: 'non' } : passe({ bulle: t.ok }); };
      m.suite = function () { var t = E(); if (t.glisse) return { v: Math.round((t.but[0] + t.but[1]) * 50) }; if (t.mots) return 'm' + ordre.filter(function (k) { return t.libre ? !s.vu['m' + k] : t.mots[k][1]; })[0]; if (t.bon !== undefined) return t.bon; return t.libre ? t.z.filter(function (z) { return !s.vu[z[0]]; })[0][0] : t.ordre[s.n]; };
    }
    return m;
  };
  M.avance = function (m) { var x = m.suite(); return typeof x === 'object' ? m.regle(x.v, true) : m.touche(x); };
  R.Moments = M; if (typeof module === 'object') module.exports = M;
})(typeof window === 'object' ? window : global);
