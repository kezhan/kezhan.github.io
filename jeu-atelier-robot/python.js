/* L'atelier du robot : les blocs, leur texte Python et leurs mots. Une ligne de texte connaît son bloc (id) et sa place dans ce bloc (sous) : c'est ce qui l'allume pendant que le robot roule. */
(function (racine) {
  'use strict';
  var COULEURS = ['noir', 'blanc', 'rouge', 'vert'];
  function nombre(n) { return String(Math.round(n * 100) / 100); }                     // Python écrit 2.5
  function virgule(n) { return nombre(n).replace('.', ','); }                          // la phrase dit 2,5
  function cond(k) {
    if (k.q === 'couleur') return 'couleur() ' + (k.non ? '!=' : '==') + ' "' + k.v + '"'; if (k.q === 'distance') return 'distance() ' + k.op + ' ' + nombre(k.v); return (k.non ? 'not ' : '') + 'contact()';
  }
  function inverse(k) { return k.q === 'distance' ? { q: 'distance', op: k.op === '<' ? '>' : '<', v: k.v } : { q: k.q, v: k.v, non: !k.non }; }
  function ecrire(prog) {
    var l = [];
    function corps(c, b, p, quoi) { if (c.length) c.forEach(function (x) { un(x, p); }); else l.push({ t: 'pass', p: p, id: null, vide: b.id, quoi: quoi }); }
    function un(b, p) {
      function dire(t, sous, q) { l.push({ t: t, p: p + (q || 0), id: b.id, sous: sous || 0, b: b }); }
      switch (b.t) {
        case 'A': dire('avance(' + nombre(b.n) + ')'); break; case 'R': dire('recule(' + nombre(b.n) + ')'); break;
        case 'V': dire((b.c === 'D' ? 'droite(' : 'gauche(') + nombre(b.a) + ')'); break;
        case 'P': dire((b.c === 'D' ? 'pivote_droite(' : 'pivote_gauche(') + nombre(b.n) + ')'); break;
        case 'M': dire('moteurs(' + b.g + ', ' + b.d + ')'); break; case 'W': dire('attends(' + nombre(b.s) + ')'); break; case 'S': dire('stop()'); break;
        case 'J': dire('while ' + cond(inverse(b.k)) + ':'); dire('moteurs(50, 50)', 1, 1); dire('stop()', 2); break;
        case 'B': dire('for i in range(' + b.n + '):'); corps(b.c, b, p + 1, 'c'); break;
        case 'T': dire('while True:'); corps(b.c, b, p + 1, 'c'); break; case 'Q': dire('while ' + cond(b.k) + ':'); corps(b.c, b, p + 1, 'c'); break;
        case 'I': dire('if ' + cond(b.k) + ':'); corps(b.c, b, p + 1, 'c'); if (b.s) { dire('else:', 9); corps(b.s, b, p + 1, 's'); } break;
      }
    }
    prog.forEach(function (b) { un(b, 0); }); return l;
  }
  function texte(prog) { return ecrire(prog).map(function (x) { return '    '.repeat(x.p) + x.t; }).join('\n') + '\n'; }

  /* ce qui se lit à l’écran : dans une autre langue, les ordres du robot sont des mots de cette langue (joueurs/textes/LANGUE/jeu-atelier-robot.js) ; le Python ne change pas */
  var ORDRES = /\b(?:pivote_droite|pivote_gauche|avance|recule|droite|gauche|moteurs|attends|stop|couleur|distance|contact|noir|blanc|rouge|vert)\b/g;
  function affiche(t) { var L = racine.Langues; return L && L.active ? t.replace(ORDRES, function (m) { return L.t(m); }) : t; }

  /* les mots, pour la voix et pour le bloc touché */
  function tours(n) { return virgule(n) + (n < 2 ? ' tour' : ' tours'); }
  function condMots(k) {
    if (k.q === 'couleur') return k.non ? 'je ne vois pas de ' + k.v : 'je vois du ' + k.v; if (k.q === 'distance') return 'le mur est à ' + (k.op === '<' ? 'moins' : 'plus') + ' de ' + k.v + ' centimètres'; return k.non ? 'je ne touche rien' : 'je touche un mur';
  }
  function mots(b) {
    switch (b.t) {
      case 'A': return 'Avance, ' + tours(b.n) + ' de roue.'; case 'R': return 'Recule, ' + tours(b.n) + ' de roue.';
      case 'V': return (b.a === 90 ? 'Un quart de tour à ' : 'Tourne de ' + b.a + ' degrés à ') + (b.c === 'D' ? 'droite.' : 'gauche.');
      case 'P': return 'Pivote à ' + (b.c === 'D' ? 'droite' : 'gauche') + ' : chaque roue fait ' + tours(b.n) + ', dans un sens contraire.';
      case 'M': return b.g === b.d ? 'Les deux moteurs à ' + b.g + '.' : 'Moteur gauche à ' + b.g + ', moteur droit à ' + b.d + '.';
      case 'W': return 'Continue comme ça pendant ' + virgule(b.s) + (b.s < 2 ? ' seconde.' : ' secondes.'); case 'S': return 'Stop : les moteurs s’arrêtent.';
      case 'J': return 'Avance jusqu’à ce que ' + condMots(b.k) + '.'; case 'B': return 'Répète ' + b.n + ' fois.'; case 'T': return 'Recommence toujours.';
      case 'Q': return 'Recommence tant que ' + condMots(b.k) + '.'; case 'I': return 'Si ' + condMots(b.k) + ', fais ceci' + (b.s ? ', sinon fais cela.' : '.');
    }
  }

  /* fabriquer, copier, chercher */
  var NEUFS = { A: { n: 1 }, R: { n: 1 }, V: { c: 'D', a: 90 }, P: { c: 'D', n: 0.5 }, M: { g: 50, d: 50 }, W: { s: 2 }, S: {}, J: { k: { q: 'couleur', v: 'rouge' } }, B: { n: 2, c: [] }, T: { c: [] }, Q: { k: { q: 'distance', op: '>', v: 10 }, c: [] }, I: { k: { q: 'couleur', v: 'noir' }, c: [], s: [] } };
  var suivant = 1;
  function copie(x) { return JSON.parse(JSON.stringify(x)); }
  function neuf(t, o) { var b = Object.assign({ t: t }, copie(NEUFS[t]), copie(o || {})); b.id = suivant++; return b; }
  function numeroter(l) { return l.map(function (b) { b = Object.assign(copie(NEUFS[b.t]), b.t === 'I' ? { s: undefined } : {}, copie(b)); b.id = suivant++; if (b.c instanceof Array) b.c = numeroter(b.c); if (b.s instanceof Array) b.s = numeroter(b.s); return b; }); }
  function parcourir(l, f, p) { l.forEach(function (b, i) { f(b, l, i, p || null); if (b.c instanceof Array) parcourir(b.c, f, b); if (b.s instanceof Array) parcourir(b.s, f, b); }); }
  function trouver(l, id) { var r = null; parcourir(l, function (b, liste, i, p) { if (b.id === id) r = { b: b, l: liste, i: i, p: p }; }); return r; }
  function compter(l) { var n = 0; parcourir(l, function () { n++; }); return n; }
  function sansId(l) { return JSON.stringify(l, function (k, v) { return k === 'id' ? undefined : v; }); }
  /* le même programme vu dans un miroir : gauche et droite s'échangent */
  function miroir(l) { l = copie(l); parcourir(l, function (b) { if (b.t === 'V' || b.t === 'P') b.c = b.c === 'G' ? 'D' : 'G'; if (b.t === 'M') { var g = b.g; b.g = b.d; b.d = g; } }); return l; }

  var P = { ecrire: ecrire, texte: texte, affiche: affiche, mots: mots, condMots: condMots, cond: cond, neuf: neuf, numeroter: numeroter, parcourir: parcourir, trouver: trouver, compter: compter, copie: copie, sansId: sansId, miroir: miroir, nombre: nombre, virgule: virgule, COULEURS: COULEURS };
  if (typeof module === 'object' && module.exports) module.exports = P; else racine.Py = P;
})(typeof self !== 'undefined' ? self : this);
