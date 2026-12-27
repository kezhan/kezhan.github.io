/* Le réseau des savoirs, calculé à partir de ce qui existe déjà : rien n'est écrit deux fois.
 * étoiles : d: domaine, j: jeu (joueurs/liens.js), s: savoir-faire (jeu-notions/), c: carte (cartes/cartes.js), g: personne (geants.js), moi : l'enfant.
 * fils : { a, b, dit, source } ; « dit » est la phrase qui explique le lien. chemin(a, b) : le plus court, sans passer par l'enfant ni, si possible, par un domaine. */
(function () {
  'use strict';
  function reseau(L, N, C, E, G) {
    var T = {}, F = [], V = {}, cles = {}, noms = {};
    function etoile(id, x) { x.id = id; T[id] = x; V[id] = []; }
    function fil(a, b, dit, plus) { var k = a < b ? a + '|' + b : b + '|' + a; if (!T[a] || !T[b]) throw new Error('fil perdu : ' + a + ' - ' + b); if (cles[k]) { if (plus) Object.assign(cles[k], plus, { dit: dit }); return; } var f = cles[k] = Object.assign({ a: a, b: b, dit: dit }, plus); F.push(f); V[a].push({ vers: b, fil: f }); V[b].push({ vers: a, fil: f }); }
    L.domaines.forEach(function (n, i) { etoile('d:' + i, { sorte: 'domaine', nom: n, dom: i }); });
    Object.keys(L.jeux).forEach(function (d) { var x = L.jeux[d]; if (!L.noms[d]) return; etoile('j:' + d, { sorte: 'jeu', nom: L.noms[d], dit: x[1], dom: x[0], lien: '../' + d + '/', image: '../jeux/apercus/' + d + '.jpg' }); fil('d:' + x[0], 'j:' + d, 'Ce jeu fait partie de « ' + L.domaines[x[0]] + ' ».'); });
    N.notions.forEach(function (n) { n.cases.forEach(function (c) { etoile('s:' + c.id, { sorte: 'savoir', nom: c.nom, dit: c.idee, dom: n.matiere === 'Physique' ? 4 : 0, notion: n.nom, niv: c.niv, lien: '../jeu-notions/#' + c.id }); }); });
    N.notions.forEach(function (n) { n.cases.forEach(function (c) {
      c.avant.forEach(function (a) { fil('s:' + a, 's:' + c.id, '« ' + c.nom + ' » s’appuie sur « ' + T['s:' + a].nom + ' ».'); });
      if (!c.avant.length) fil('d:' + T['s:' + c.id].dom, 's:' + c.id, 'Tout commence ici.');
      (c.jeux || []).forEach(function (j) { var d = 'j:' + j[0].split('/')[0]; if (T[d]) fil('s:' + c.id, d, 'On s’entraîne dans ce jeu.'); });
    }); });
    C.forEach(function (c) { if (G.gens[c.id]) return; var j = (G.cartes[c.id] || '').split(' ').filter(Boolean); if (!j.length) throw new Error('carte sans jeu : ' + c.id); j = j.map(function (x) { return 'j:jeu-' + x; });
      etoile('c:' + c.id, { sorte: 'carte', nom: c.nom, dit: c.decrit || c.fait, dom: T[j[0]] ? T[j[0]].dom : 4, carte: c.id, lien: '../cartes/#' + c.id, image: '../cartes/images/' + c.id + '.webp' }); j.forEach(function (x) { fil('c:' + c.id, x, 'Cette carte va bien avec ce jeu.'); }); });
    var carte = {}; C.forEach(function (c) { carte[c.id] = 1; });
    Object.keys(G.gens).forEach(function (g) { var x = G.gens[g], p = T[x[4][0]]; if (!p) throw new Error('lien perdu : ' + g); etoile('g:' + g, { sorte: 'gens', nom: x[0], an: x[1], quand: x[2], dit: x[3], dom: p.dom, carte: carte[g] ? g : '', lien: carte[g] ? '../cartes/#' + g : '', image: 'visages/' + g + '.webp' }); });
    Object.keys(G.gens).forEach(function (g) { G.gens[g][4].forEach(function (x) { fil(x, 'g:' + g, x[0] === 's' ? 'Une idée de ' + G.gens[g][0] + '.' : x[0] === 'c' ? G.gens[g][0] + ' a fait avancer cette question.' : 'Dans ce jeu, on marche sur les pas de ' + G.gens[g][0] + '.'); }); });
    Object.keys(E.savoirs).forEach(function (s) { var o = E.savoirs[s]; Object.keys(o.gens).forEach(function (k) { fil('s:' + k, 'g:' + o.gens[k][0], o.gens[k][1]); }); Object.keys(o.pouvoirs).forEach(function (p) { fil('c:' + p, 's:' + N.notions.filter(function (n) { return n.id === s; })[0].cases[0].id, 'Mieux tu comprends, plus cette carte devient forte.'); }); });
    G.ponts.forEach(function (x) { fil('j:' + x[0], 'j:' + x[1], x[2]); });
    G.suites.forEach(function (x) { fil('g:' + x[0], 'g:' + x[1], x[2], { suite: 1, source: x[3], de: 'g:' + x[0] }); });
    function chemin(a, b) {
      var d = {}, p = {}, reste = {}, u, id; d[a] = 0; reste[a] = 1;
      for (;;) { u = null; for (id in reste) if (u === null || d[id] < d[u]) u = id; if (u === null) return []; if (u === b) break; delete reste[u];
        V[u].forEach(function (v) { if (v.vers === 'moi') return; var c = d[u] + (v.vers[0] === 'd' ? 6 : v.fil.suite ? 0.8 : 1); if (d[v.vers] === undefined || c < d[v.vers]) { d[v.vers] = c; p[v.vers] = u; reste[v.vers] = 1; } }); }
      var r = [b]; while (r[0] !== a) r.unshift(p[r[0]]); return r;
    }
    // les cartes qu'un jeu fait gagner, dans l'ordre : les siennes, puis, s'il en a moins de quatre, les plus proches dans l'univers (chaque jeu commence à un autre endroit de la liste, pour que deux voisins ne donnent pas les mêmes)
    function cartesDuJeu(d) {
      var de = 'j:' + d, ok = {}, r = [], vu = {}, ici = [de], suite, tour = 0, i; if (!T[de]) return r; C.forEach(function (c) { if (!c.gagne) ok[c.id] = 1; }); for (i = 0; i < d.length; i++) tour += d.charCodeAt(i) * (i + 1); vu[de] = 1;
      function dansLes(l) { return l.map(function (e) { return T[e].carte; }).filter(function (c) { return c && ok[c]; }); }
      while (ici.length && (r.length < 4 || ici[0] === de)) {
        suite = []; ici.forEach(function (e) { V[e].forEach(function (v) { if (!vu[v.vers] && v.vers !== 'moi') { vu[v.vers] = 1; suite.push(v.vers); } }); }); var l = dansLes(suite), n = ici[0] === de ? l.length : 4 - r.length;
        if (l.length) { i = n < l.length ? tour % l.length : 0; r = r.concat(l.slice(i).concat(l.slice(0, i)).slice(0, n)); } ici = suite;
      }
      return r;
    }
    return { cartesDuJeu: cartesDuJeu, etoiles: T, fils: F, voisins: V, fil: fil, etoile: etoile, entre: function (a, b) { return cles[a < b ? a + '|' + b : b + '|' + a]; }, chemin: chemin };
  }
  if (typeof module === 'object') module.exports = reseau; if (typeof window === 'object') window.reseau = reseau;
})();
