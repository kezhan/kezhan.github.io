// L'atelier des guirlandes : la simulation électrique, partagée par le jeu (navigateur) et par verifier.js (node).
// Le plateau est une grille de cases. Chaque pièce touche ses voisines par le milieu de ses côtés (0 nord, 1 est, 2 sud, 3 ouest).
// On résout le vrai réseau (loi des nœuds) : chaque demi-fil est une petite résistance, l'ampoule une grosse,
// la pile une source de 4,5 V avec sa résistance interne. On connaît ainsi le courant dans chaque morceau de fil.
(function (racine, fabrique) {
  if (typeof module === 'object' && module.exports) module.exports = fabrique();
  else racine.Sim = fabrique();
})(this, function () {
  'use strict';
  var V = 4.5, R_INT = 0.2, R_AMP = 10, R_FIL = 0.002, FUITE = 1e-7;
  var I_NOM = V / (R_AMP + R_INT);          // courant d'une ampoule seule sur une pile : la référence « brille fort »
  var SEUIL_COURT = 8;                       // ampères : au-delà, la pile est en court-circuit
  var ALLUMEE = 0.25, FORTE = 0.8, ETEINTE = 0.05;
  var FORMES = { I: [0, 2], L: [0, 1], T: [0, 1, 2], X: [0, 1, 2, 3] };
  var OBJETS = {
    cle: { nom: 'la clé', court: 'clé', conduit: true, dit: 'La clé est en métal : le courant passe !' },
    cuillere: { nom: 'la cuillère', court: 'cuillère', conduit: true, dit: 'La cuillère est en métal : le courant passe !' },
    piece: { nom: 'la pièce de monnaie', court: 'pièce', conduit: true, dit: 'La pièce de monnaie est en métal : le courant passe !' },
    crayon: { nom: 'la mine de crayon', court: 'crayon', conduit: true, r: 10, dit: 'La mine de crayon est en graphite : le courant passe, mais elle le freine.' },
    trombone: { nom: 'le trombone', court: 'trombone', conduit: true, dit: 'Le trombone est en métal : le courant passe !' },
    gomme: { nom: 'la gomme', court: 'gomme', conduit: false, dit: 'La gomme est isolante : elle arrête le courant.' },
    ficelle: { nom: 'la ficelle', court: 'ficelle', conduit: false, dit: 'La ficelle est isolante : elle arrête le courant.' },
    regle: { nom: 'la règle en plastique', court: 'règle', conduit: false, dit: 'La règle en plastique est isolante : elle arrête le courant.' },
    bouchon: { nom: 'le bouchon', court: 'bouchon', conduit: false, dit: 'Le bouchon en liège est isolant : il arrête le courant.' }
  };

  function portsCanon(p) { return p.t === 'fil' ? FORMES[p.f] : p.t === 'vv' ? [3, 0, 2] : [3, 1]; }   // pièces à deux bornes : ouest (−) et est (+)
  function ports(p) { return portsCanon(p).map(function (k) { return (k + p.r) % 4; }); }
  // une pile retournée relie les mêmes bords, mais ce n'est pas la même chose
  function memesPorts(a, b) { return (a.t !== 'pile' || b.t !== 'pile' || a.r === b.r) && ports(a).sort().join() === ports(b).sort().join(); }

  // résistance d'une moitié de pièce, ou 0 si le courant ne peut pas la traverser
  function demiResistance(p) {
    if (p.t === 'fil') return R_FIL;
    if (p.t === 'amp') return p.retire ? 0 : R_AMP / 2;
    if (p.t === 'inter') return p.ferme ? R_FIL : 0;
    if (p.t === 'vv') return R_FIL;
    if (p.t === 'objet') return !OBJETS[p.quoi] || !OBJETS[p.quoi].conduit ? 0 : OBJETS[p.quoi].r / 2 || R_FIL;
    return 0;
  }

  function resoudre(G, b) {                  // pivot de Gauss, G est petite (une centaine de nœuds au plus)
    var n = b.length, i, j, k, m, t;
    for (k = 0; k < n; k++) {
      m = k;
      for (i = k + 1; i < n; i++) if (Math.abs(G[i][k]) > Math.abs(G[m][k])) m = i;
      if (m !== k) { t = G[k]; G[k] = G[m]; G[m] = t; t = b[k]; b[k] = b[m]; b[m] = t; }
      for (i = k + 1; i < n; i++) {
        var f = G[i][k] / G[k][k];
        if (!f) continue;
        for (j = k; j < n; j++) G[i][j] -= f * G[k][j];
        b[i] -= f * b[k];
      }
    }
    for (i = n - 1; i >= 0; i--) {
      t = b[i];
      for (j = i + 1; j < n; j++) t -= G[i][j] * b[j];
      b[i] = t / G[i][i];
    }
    return b;
  }

  // cases : tableau de w*h pièces (ou null). Rend, pour chaque case, le courant entrant par chaque côté (i[0..3]),
  // la luminosité p des ampoules (1 = une ampoule seule sur une pile) et le courant I débité par les piles.
  function simuler(w, h, cases) {
    var ids = {}, n = 0, branches = [];
    function noeud(cle) { if (!(cle in ids)) ids[cle] = n++; return ids[cle]; }
    function bord(x, y, c) {
      return noeud(c === 0 ? 'h' + x + ',' + y : c === 2 ? 'h' + x + ',' + (y + 1) : c === 3 ? 'v' + x + ',' + y : 'v' + (x + 1) + ',' + y);
    }
    cases.forEach(function (p, i) {
      if (!p) return;
      var x = i % w, y = (i - x) / w;
      if (p.t === 'pile') {
        branches.push({ i: i, pile: true, moins: (3 + p.r) % 4, plus: (1 + p.r) % 4,
          a: bord(x, y, (3 + p.r) % 4), b: bord(x, y, (1 + p.r) % 4), g: 1 / R_INT, j: V / R_INT });
        return;
      }
      var r = demiResistance(p);
      if (!r) return;
      var c = noeud('c' + i);
      ports(p).forEach(function (s, k) { if (p.t === 'vv' && k === (p.ferme ? 2 : 1)) return; branches.push({ i: i, cote: s, a: bord(x, y, s), b: c, g: 1 / r }); });
    });
    var res = { cases: cases.map(function (p) { return p ? { i: [0, 0, 0, 0], p: 0, I: 0 } : null; }), court: false, courant: false, w: w, h: h };
    if (!n) return res;
    var G = [], b = [], k;
    for (k = 0; k < n; k++) { G.push(new Float64Array(n)); G[k][k] = FUITE; b.push(0); }
    branches.forEach(function (br) {
      G[br.a][br.a] += br.g; G[br.b][br.b] += br.g; G[br.a][br.b] -= br.g; G[br.b][br.a] -= br.g;
      if (br.pile) { b[br.b] += br.j; b[br.a] -= br.j; }
    });
    var v = resoudre(G, b);
    branches.forEach(function (br) {
      var c = res.cases[br.i];
      if (br.pile) {
        var I = br.j - br.g * (v[br.b] - v[br.a]);      // courant qui sort par la borne +
        c.I = I; c.i[br.moins] = I; c.i[br.plus] = -I;
        if (Math.abs(I) > SEUIL_COURT) res.court = true;
        if (Math.abs(I) > ETEINTE * I_NOM) res.courant = true;
      } else {
        c.i[br.cote] = (v[br.a] - v[br.b]) * br.g;
      }
    });
    cases.forEach(function (p, i) {
      if (p && p.t === 'amp') res.cases[i].p = Math.max.apply(null, res.cases[i].i.map(Math.abs)) / I_NOM;
    });
    return res;
  }

  function ampoules(cases) { var l = []; cases.forEach(function (p, i) { if (p && p.t === 'amp') l.push(i); }); return l; }

  // but : {} = toutes les ampoules allumées ; { fort: true } = toutes bien brillantes ; { seules: [1] } = celles-là et pas les autres
  //       { niveaux: [[mini, maxi]…] } = la luminosité de chacune ; { logique: [règle…] } = une règle par ampoule, dans toutes les positions des boutons
  function gagne(but, res, cases) {
    but = but || {};
    if (but.logique) return logique(but.logique, res.w, res.h, cases);
    if (res.court) return false;
    var amps = ampoules(cases);
    if (!amps.length) return false;
    return amps.every(function (i, k) {
      var p = cases[i].retire ? 0 : res.cases[i].p;
      if (but.sens && sensDe(cases[i], res.cases[i]) !== but.sens[k]) return false;
      if (but.niveaux) return p >= but.niveaux[k][0] && p <= but.niveaux[k][1];
      if (but.seules) return but.seules.indexOf(k) >= 0 ? p >= ALLUMEE : p < ETEINTE;
      return p >= (but.fort ? FORTE : ALLUMEE);
    });
  }

  // une hélice tourne comme une montre quand le courant entre par sa première borne, à l'envers quand il entre par l'autre
  function sensDe(p, r) { var i = r.i[(3 + p.r) % 4]; return Math.abs(i) < ALLUMEE * I_NOM ? 0 : i > 0 ? 1 : -1; }

  function boutons(cases) { var l = []; cases.forEach(function (p, i) { if (p && (p.t === 'inter' || p.t === 'vv')) l.push(i); }); return l; }
  function permutations(n) {
    if (!n) return [[]];
    var l = [];
    permutations(n - 1).forEach(function (q) { for (var k = 0; k < n; k++) l.push(q.slice(0, k).concat(n - 1, q.slice(k))); });
    return l;
  }
  // on essaie les 2^n positions des boutons, puis on cherche une façon de les nommer a, b, c qui respecte toutes les règles.
  // Un va-et-vient n'a pas de position « fermée » : ses deux positions peuvent jouer l'un ou l'autre rôle.
  function logique(regles, w, h, cases) {
    var bs = boutons(cases), n = bs.length, table = [], m, k;
    if (n !== Math.max.apply(null, regles.map(function (f) { return f.length; })) || ampoules(cases).length !== regles.length) return false;
    for (m = 0; m < 1 << n; m++) {
      var c = cases.map(function (p) { var q = {}; if (!p) return null; for (var x in p) q[x] = p[x]; return q; });
      bs.forEach(function (i, j) { c[i].ferme = !!(m >> j & 1); });
      var r = simuler(w, h, c);
      if (r.court) return false;
      var ligne = ampoules(c).map(function (i) { var p = r.cases[i].p; return p >= ALLUMEE ? 1 : p < ETEINTE ? 0 : 2; });
      if (ligne.indexOf(2) >= 0) return false;
      table.push(ligne);
    }
    var noms = permutations(n);
    for (k = 0; k < 1 << n; k++) {
      if (bs.some(function (i, j) { return k >> j & 1 && cases[i].t !== 'vv'; })) continue;
      if (noms.some(function (nom) {
        return table.every(function (ligne, m) {
          var v = nom.map(function (j) { return !!((m ^ k) >> j & 1); });
          return regles.every(function (f, a) { return +!!f.apply(null, v) === ligne[a]; });
        });
      })) return true;
    }
    return false;
  }

  return { boutons: boutons, V: V, I_NOM: I_NOM, ALLUMEE: ALLUMEE, FORTE: FORTE, ETEINTE: ETEINTE, FORMES: FORMES, OBJETS: OBJETS,
    portsCanon: portsCanon, ports: ports, memesPorts: memesPorts, simuler: simuler, ampoules: ampoules, sensDe: sensDe, gagne: gagne };
});
