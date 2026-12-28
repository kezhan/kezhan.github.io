// Lire la réponse d'un enfant quand on ne lui montre pas le modèle : une dictée, un nombre à trouver. Deux jugements séparés.
//
//   Lecture.lis(traits, ['chat'])  ->  { sens: 'juste' | 'faux' | 'illisible' | 'rien', lu: ce qui est écrit, forme: null ou { code, texte, ch }, boite: où l'on hésite }
//     traits : comme pour Juge.mot ; la liste : les réponses acceptées, la première est celle qu'on attend
//
// Le juge COMPARE, il ne lit pas. Ici, on lui fait comparer l'encre à ce que l'enfant a pu vouloir écrire : tous les chiffres pour un nombre, toutes
// les lettres pour une lettre, et pour un mot les fautes d'orthographe que l'on fait vraiment (une lettre oubliée ou doublée, un accent, un son écrit autrement).
//   juste      : on reconnait la réponse. Une lettre tremblée, trop grande, faite à l'envers ou en miroir reste juste ; « forme » dit laquelle montrer.
//   faux       : on lit NETTEMENT autre chose. Il faut une autre lecture bien formée, et plus proche de l'encre que la réponse.
//   illisible  : tout le reste. Ce n'est jamais une faute : on demande de réécrire.
// Mesures : node ecriture/outils/lire.js (tracés fabriqués, aucune vraie main).
(function () {
  'use strict';
  var J = window.Juge, L = window.LettresEcrites, NET = 0.05, MAX = 0.6, CHIFFRES = '0123456789'.split(''), ALPHA = 'abcdefghijklmnopqrstuvwxyz'.split('');
  function oui(v) { return v.avis === 'bien' || v.avis === 'presque'; }
  function boite(l) { var b = { x0: 1e9, x1: -1e9, y0: 1e9, y1: -1e9 }; l.forEach(function (t) { t.forEach(function (p) { b.x0 = Math.min(b.x0, p.x); b.x1 = Math.max(b.x1, p.x); b.y0 = Math.min(b.y0, p.y); b.y1 = Math.max(b.y1, p.y); }); }); return b; }
  function miroir(l) { var b = boite(l); return l.map(function (t) { return t.map(function (p) { return { x: b.x0 + b.x1 - p.x, y: p.y }; }); }); }
  function cout(v) { return v.cout === undefined ? 9 : v.cout; }
  // le conseil sur la forme, quand il parle d'une lettre qu'on peut montrer ; ce qui reste juste même mal fait
  var FAIT = /^(sens|ouvert|haut|bas|ligne|jambe|loin|taille|ordre|petit|grand|pente|espace)$/;
  function forme(v, ch) { var c = v.conseil; return c ? { code: c.code, texte: c.texte, ch: c.ch || ch || '' } : null; }

  // un seul signe : celui qui ressemble le plus à l'encre, et de combien il devance le suivant. Un bon tracé coûte moins de 0,2, un autre chiffre plus de 0,2.
  function vite(l, m) { return cout(J.mot(l, m, { langue: 'fr', vite: true })); }
  function avis(l, m) { return J.mot(l, m, { langue: 'fr' }); }
  function signe(l, parmi) { var r = parmi.map(function (ch) { return { ch: ch, c: vite(l, ch), l: l }; }).sort(function (a, b) { return a.c - b.c; }); r[0].net = r.length > 1 ? r[1].c - r[0].c : 9; r[0].tous = r; return r[0]; }
  // 3 et 7 tournés de l'autre côté ne sont pas des fautes de calcul : on compare aussi l'encre vue dans un miroir
  function chiffre(l) { var s = signe(l, CHIFFRES), m; if (s.c < 0.2) return s; m = signe(miroir(l), CHIFFRES); if (m.c < s.c - 0.12 && m.c < 0.4 && '018'.indexOf(m.ch) < 0) { m.miroir = true; return m; } return s; }

  // un nombre : les traits, de gauche à droite, rangés en chiffres d'un à trois traits ; on garde le rangement qui coûte le moins
  function nombre(traits, bon) {
    var T = traits.map(function (t) { var b = boite([t]); return { t: t, b: b, x: (b.x0 + b.x1) / 2, l: Math.max(20, b.x1 - b.x0 + b.y1 - b.y0) }; }).sort(function (a, b) { return a.x - b.x; }), H = boite(traits), h = H.y1 - H.y0, n = T.length, best = [{ c: 0, s: [] }], i, k; if (n > 10) return null;
    for (i = 1; i <= n; i++) { best[i] = null; for (k = 1; k <= 3 && k <= i; k++) {
      if (!best[i - k]) continue; var g = T.slice(i - k, i), l = g.map(function (x) { return x.t; }), b = boite(l); if (b.y1 - b.y0 < 0.45 * h) continue;
      if (k > 1 && !g.every(function (x, j) { return !j || x.b.x0 < boite(l.slice(0, j)).x1 + 0.12 * h; })) continue;      // deux traits d'un même chiffre se touchent presque
      l = traits.filter(function (t) { return l.indexOf(t) >= 0; });      // dans l'ordre où ils ont été tracés
      var s = chiffre(l), c = best[i - k].c + (s.c + 0.12) * g.reduce(function (a, x) { return a + x.l; }, 0); if (!best[i] || c < best[i].c) best[i] = { c: c, s: best[i - k].s.concat([Object.assign({ b: b }, s)]) };
    } }
    return best[n] && best[n].s;
  }
  function lisNombre(traits, bon) {
    var s = nombre(traits), v, mal = null, flou; if (s) {
      var lu = s.map(function (x) { return x.ch; }).join('').replace(/^0+(?=\d)/, ''), pareil = s.length === bon.length && s.every(function (x, i) { return x.ch === bon[i] || !x.miroir && x.tous.some(function (y) { return y.ch === bon[i] && y.c - x.c < NET; }); });
      flou = s.filter(function (x, i) { return x.c > 0.55; })[0]; if ((pareil || lu === bon) && !flou) {      // un chiffre qui hésite entre le bon et un autre est le bon
        s.forEach(function (x) { var v = avis(x.l, x.ch); if (x.miroir) mal = { code: 'miroir', texte: 'Ton ' + x.ch + ' regarde de l’autre côté.', ch: x.ch, p: 99 }; else if (v.conseil && !(mal && mal.p >= x.c)) { mal = forme(v, x.ch); mal.p = x.c; } }); return { sens: 'juste', lu: bon, forme: mal };
      }
      flou = s.filter(function (x) { return x.c > 0.32 || x.net < NET; })[0]; if (!flou) return { sens: 'faux', lu: lu, forme: null };
    }
    v = J.mot(traits, bon, { langue: 'fr' }); if (oui(v) && cout(v) < 0.4 && (!s || s.length !== bon.length)) return { sens: 'juste', lu: bon, forme: forme(v) };      // deux chiffres attachés l'un à l'autre
    return { sens: 'illisible', lu: '', forme: null, boite: flou && flou.b };
  }

  function lisLettre(traits, bon) {
    var bas = bon.toLowerCase(), l = L.base(bas) === bas ? ALPHA : ALPHA.concat([bas]), s = signe(traits, l.concat([bas.toUpperCase()].filter(L.connu)));
    var x = s.tous.filter(function (r) { return r.ch.toLowerCase() === bas; })[0], y = s.tous.filter(function (r) { return r.ch.toLowerCase() !== bas; })[0], vx = avis(traits, x.ch), fait = oui(vx) || vx.conseil && FAIT.test(vx.conseil.code);
    if (x.c < 0.45 && x.c - y.c < NET && (fait || x === s)) return { sens: 'juste', lu: bon, forme: forme(vx, x.ch) };
    if (y.c < 0.18 && x.c - y.c >= 0.09 && oui(avis(traits, y.ch))) return { sens: 'faux', lu: y.ch, forme: null }; return { sens: 'illisible', lu: '', forme: null, boite: boite(traits) };
  }

  // les fautes qu'on fait vraiment en écrivant un mot français sous la dictée
  var SONS = [['eau', 'o', 'au'], ['au', 'o', 'eau'], ['o', 'au', 'eau'], ['ph', 'f'], ['f', 'ph'], ['qu', 'k', 'c'], ['k', 'c', 'qu'], ['c', 'k', 's', 'ss', 'qu'], ['ç', 'c', 's', 'ss'], ['ss', 's', 'c'], ['s', 'ss', 'c', 'z'], ['z', 's'], ['ain', 'in', 'ein', 'un'], ['in', 'ain', 'un', 'im'], ['ai', 'è', 'é', 'e', 'ei'], ['è', 'é', 'e', 'ai'], ['é', 'e', 'è', 'er', 'ez'], ['ê', 'e', 'é', 'è', 'ai'], ['en', 'an'], ['an', 'en'], ['am', 'an', 'en'], ['em', 'en', 'an'], ['om', 'on'], ['on', 'om'], ['g', 'j', 'gu'], ['j', 'g'], ['gu', 'g'], ['ch', 'j', 'sh', 'c'], ['oi', 'oua', 'oit'], ['ou', 'u', 'o'], ['u', 'ou'], ['il', 'ille', 'y'], ['ill', 'll', 'y'], ['y', 'i'], ['œ', 'e'], ['à', 'a'], ['â', 'a'], ['î', 'i'], ['ô', 'o'], ['û', 'u'], ['ù', 'u'], ['b', 'd', 'p'], ['d', 'b', 't'], ['p', 'q', 'b'], ['q', 'p'], ['t', 'd'], ['v', 'f'], ['m', 'n'], ['n', 'm']];
  function fautes(m) {
    var o = {}, i; function met(x) { if (x && x !== m) o[x] = 1; }
    for (i = 0; i < m.length; i++) { met(m.slice(0, i) + m.slice(i + 1)); if (/[lnmprstfc]/.test(m[i]) && m[i] !== m[i - 1] && i) met(m.slice(0, i) + m[i] + m.slice(i)); if (i && m[i] !== m[i - 1]) met(m.slice(0, i - 1) + m[i] + m[i - 1] + m.slice(i + 1)); }
    SONS.forEach(function (s) { for (i = m.indexOf(s[0]); i >= 0; i = m.indexOf(s[0], i + 1)) s.slice(1).forEach(function (x) { met(m.slice(0, i) + x + m.slice(i + s[0].length)); }); });
    ['s', 'e', 't', 'x', 'es', 'd'].forEach(function (f) { met(m + f); }); return Object.keys(o);
  }
  function lisMot(traits, bons) {
    var mieux = null, i, v, j, c, autre = null, l; for (i = 0; i < bons.length; i++) { v = J.mot(traits, bons[i], { langue: 'fr' }); if (!mieux || oui(v) && !oui(mieux.v) || oui(v) === oui(mieux.v) && cout(v) < cout(mieux.v)) mieux = { m: bons[i], v: v }; } v = mieux.v;
    // le juge laisse passer une lettre de plus à la fin, comme une liaison : « froides » pour « froide » est pourtant une vraie faute
    if (oui(v)) { ['s', 'x', 'e', 't', 'es'].forEach(function (f) { if (bons.indexOf(mieux.m + f) >= 0) return; var c = vite(traits, mieux.m + f); if (c < cout(v) - 0.055 && (!autre || c < autre.c)) autre = { m: mieux.m + f, c: c }; }); if (autre && oui(avis(traits, autre.m))) return { sens: 'faux', lu: autre.m, forme: null }; autre = null; }
    if (v.avis === 'rien') return { sens: 'rien', lu: '', forme: null }; if (oui(v) || v.conseil && FAIT.test(v.conseil.code) && cout(v) < MAX) return { sens: 'juste', lu: mieux.m, forme: forme(v) };
    if (cout(v) > 0.8) return { sens: 'illisible', lu: '', forme: null };      // rien à voir avec ce mot : ce n'est pas une faute d'orthographe
    // une faute laisse sa trace à un endroit : on n'essaie que celles qui changent le mot près des lettres les moins bien posées
    var faible = (v.lettres || []).filter(function (l) { return !L.marques(l.ch).length; }).concat((v.lettres || []).filter(function (l) { return L.marques(l.ch).length; })).sort(function (a, b) { return b.note - a.note; }).slice(0, 2).map(function (l) { return l.rang; }); if (v.conseil && v.conseil.rang >= 0) faible.push(v.conseil.rang);
    l = fautes(mieux.m).filter(function (x) { if (bons.indexOf(x) >= 0) return false; var a = 0, z = 0, m = mieux.m; while (a < m.length && m[a] === x[a]) a++; while (z < m.length - a && z < x.length - a && m[m.length - 1 - z] === x[x.length - 1 - z]) z++; return !faible.length || faible.some(function (r) { return r >= a - 1 && r <= m.length - z; }); }); for (j = 0; j < l.length; j++) { c = vite(traits, l[j]); if (!autre || c < autre.c) autre = { m: l[j], c: c }; }
    if (autre && autre.c < cout(v) - NET * 0.6 && autre.c < 0.4 && oui(avis(traits, autre.m))) return { sens: 'faux', lu: autre.m, forme: null };
    return { sens: 'illisible', lu: '', forme: null, boite: v.conseil && v.conseil.code !== 'manque' ? v.conseil.boite : null };
  }

  function lis(traits, bons) {
    traits = traits.filter(function (t) { return t && t.length; }); bons = [].concat(bons).map(String); var b = traits.length && boite(traits); if (!b || Math.max(b.x1 - b.x0, b.y1 - b.y0) < 26) return { sens: 'rien', lu: '', forme: null };
    return /^\d+$/.test(bons[0]) ? lisNombre(traits, bons[0]) : bons[0].length === 1 ? lisLettre(traits, bons[0]) : lisMot(traits, bons);
  }
  window.Lecture = { lis: lis, fautes: fautes };
})();
