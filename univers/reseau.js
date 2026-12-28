/* Le réseau des savoirs, calculé à partir de ce qui existe déjà : rien n'est écrit deux fois.
 * S (facultatif) : les étoiles des jeux (etoiles.js) et les fils écrits à la main (fils.js). Sans lui, ou s'il manque un fichier, le reste marche.
 * étoiles : d: domaine, j: jeu (joueurs/liens.js), s: savoir-faire (jeu-notions/), c: carte (cartes/cartes.js), g: personne (geants.js), moi : l'enfant.
 * fils : { a, b, dit, retour, force, source } ; « dit » explique le lien de a vers b, « retour » de b vers a (la même phrase si elle est vide). raison(de, vers) rend la bonne.
 * raisons.js remplace les phrases toutes faites (marque toute: 1) par une raison écrite, sans rien changer d'autre. ordre(x, y) rend les deux étoiles dans le sens où la phrase se lit : « A prépare B » se dessine A puis B, d'où qu'on vienne.
 * Un fil sans raison n'existe pas : une carte et un jeu qui vont ensemble sans phrase écrite (fils.js) servent seulement à gagner la carte (cartesDuJeu).
 * autour(étoile, combien, petit) : les voisines à montrer, sept au plus, trois au plus par place, rangées en quatre places : vient, sert, essai, pareil. chemin(a, b) : le plus court, sans passer par l'enfant ni, si possible, par un domaine. */
(function () {
  'use strict';
  function reseau(L, N, C, E, G, S) {
    var T = {}, F = [], V = {}, P = {}, cles = {}, pres = {}, perdus = [], neuf = 0, H = S && S.fils || { fils: [], cartes: {} };
    function etoile(id, x) { x.id = id; if (!x.forme) x.forme = { jeu: 'jeu', savoir: 'idee', gens: 'gens', carte: 'histoire' }[x.sorte] || ''; T[id] = x; V[id] = []; P[id] = []; }
    // P : qui est près de qui, pour les cartes à gagner ; il ne change pas quand on ajoute une histoire ou une raison
    function pre(a, b) { var k = a < b ? a + '|' + b : b + '|' + a; if (neuf || pres[k] || !T[a] || !T[b]) return; pres[k] = 1; P[a].push(b); P[b].push(a); }
    function fil(a, b, dit, plus) { var k = a < b ? a + '|' + b : b + '|' + a; if (!T[a] || !T[b]) { if (!neuf) throw new Error('fil perdu : ' + a + ' - ' + b); perdus.push(a + ' - ' + b); return; } pre(a, b); if (cles[k]) { if (plus && (!neuf || (plus.force || 0) >= (cles[k].force || 0))) Object.assign(cles[k], { retour: '' }, plus, { a: a, b: b, dit: dit }); return; } var f = cles[k] = Object.assign({ a: a, b: b, dit: dit }, plus); F.push(f); V[a].push({ vers: b, fil: f }); V[b].push({ vers: a, fil: f }); }
    L.domaines.forEach(function (n, i) { etoile('d:' + i, { sorte: 'domaine', nom: n, dom: i }); });
    Object.keys(L.jeux).forEach(function (d) { var x = L.jeux[d]; if (!L.noms[d]) return; etoile('j:' + d, { sorte: 'jeu', nom: L.noms[d], dit: x[1], dom: x[0], lien: '../' + d + '/', image: '../jeux/apercus/' + d + '.jpg' }); fil('d:' + x[0], 'j:' + d, '« ' + L.noms[d] + ' » est rangé dans « ' + L.domaines[x[0]] + ' ».'); });
    N.notions.forEach(function (n) { n.cases.forEach(function (c) { etoile('s:' + c.id, { sorte: 'savoir', nom: c.nom, dit: c.idee, dom: { Physique: 4, 'Sciences de la vie': 4, 'Français': 3, Musique: 8 }[n.matiere] || 0, notion: n.nom, niv: c.niv, lien: '../jeu-notions/#' + c.id }); }); });
    N.notions.forEach(function (n) { n.cases.forEach(function (c) {
      c.avant.forEach(function (a) { fil('s:' + a, 's:' + c.id, '« ' + c.nom + ' » s’appuie sur « ' + T['s:' + a].nom + ' ».', { force: 60, avant: 's:' + a, toute: 1 }); });
      if (!c.avant.length) fil('d:' + T['s:' + c.id].dom, 's:' + c.id, '« ' + n.nom + ' » commence par cette idée : « ' + c.nom + ' ».');
      (c.jeux || []).forEach(function (j) { var d = 'j:' + j[0].split('/')[0]; if (T[d]) fil('s:' + c.id, d, 'Pour t’entraîner à « ' + c.nom + ' » : joue à « ' + T[d].nom + ' ».', { retour: '« ' + T[d].nom + ' » fait travailler cette idée : « ' + c.nom + ' ».', force: 50, toute: 1 }); });
    }); });
    C.forEach(function (c) { if (G.gens[c.id]) return; var j = (G.cartes[c.id] || '').split(' ').filter(Boolean); if (!j.length) throw new Error('carte sans jeu : ' + c.id); j = j.map(function (x) { return 'j:jeu-' + x; });
      etoile('c:' + c.id, { sorte: 'carte', nom: c.nom.replace(/'/g, '’'), dit: c.decrit || c.fait, dom: T[j[0]] ? T[j[0]].dom : 4, carte: c.id, lien: '../cartes/#' + c.id, image: '../cartes/images/' + c.id + '.webp' }); j.forEach(function (x) { var dit = (H.cartes[c.id] || {})[x.slice(6)]; if (dit) fil('c:' + c.id, x, dit, { force: 55 }); else pre('c:' + c.id, x); }); });
    var carte = {}; C.forEach(function (c) { carte[c.id] = 1; });
    Object.keys(G.gens).forEach(function (g) { var x = G.gens[g], p = T[x[4][0]]; if (!p) throw new Error('lien perdu : ' + g); etoile('g:' + g, { sorte: 'gens', nom: x[0], an: x[1], quand: x[2], dit: x[3], dom: p.dom, carte: carte[g] ? g : '', lien: carte[g] ? '../cartes/#' + g : '', image: 'visages/' + g + '.webp' }); });
    Object.keys(G.gens).forEach(function (g) { G.gens[g][4].forEach(function (x) { var q = G.gens[g][0]; fil(x, 'g:' + g, 'Derrière « ' + T[x].nom + ' », il y a quelqu’un : ' + q + '.', { retour: x[0] === 'j' ? 'Dans « ' + T[x].nom + ' », on marche sur les pas de ' + q + '.' : q + ' a ouvert le chemin vers « ' + T[x].nom + ' ».', force: 65, toute: 1 }); }); });
    Object.keys(E.savoirs).forEach(function (s) { var o = E.savoirs[s]; Object.keys(o.gens).forEach(function (k) { fil('s:' + k, 'g:' + o.gens[k][0], o.gens[k][1]); }); Object.keys(o.pouvoirs).forEach(function (p) { fil('c:' + p, 's:' + N.notions.filter(function (n) { return n.id === s; })[0].cases[0].id, 'La carte « ' + T['c:' + p].nom + ' » devient plus forte quand tu comprends cette idée.', { retour: 'Comprends cette idée, et la carte « ' + T['c:' + p].nom + ' » devient plus forte.', force: 40, toute: 1 }); }); });
    G.ponts.forEach(function (x) { fil('j:' + x[0], 'j:' + x[1], x[2], { force: 60 }); });
    G.suites.forEach(function (x) { fil('g:' + x[0], 'g:' + x[1], x[2], { suite: 1, source: x[3], de: 'g:' + x[0], force: 70 }); });
    // les étoiles des jeux, puis les fils écrits à la main : ils remplacent une phrase toute faite, jamais l'inverse
    neuf = 1; if (S && S.savoirs) { S.savoirs.etoiles.forEach(function (x) { etoile(x.id, x); }); S.savoirs.fils.forEach(function (x) { fil(x[0], x[1], x[2], Object.assign({ retour: x[3] }, x[4])); }); }
    // « ça ressemble à » : écrit avec l'idée (jeu-notions/mots.js), la même raison dans les deux sens
    N.notions.forEach(function (n) { n.cases.forEach(function (c) { (c.pareil || []).forEach(function (q) { fil('s:' + q[0], 's:' + c.id, q[1], { retour: '', force: 80 }); }); }); });
    H.fils.forEach(function (x) { fil(x[0], x[1], x[2], { retour: x[3] || '', force: 100, main: 1, toute: 0, sert: x[4] === 'sert' }); });
    var R = S && S.raisons || {}; Object.keys(R).forEach(function (a) { Object.keys(R[a]).forEach(function (b) { var f = cles[a < b ? a + '|' + b : b + '|' + a]; if (!f || !f.toute) { perdus.push(a + ' - ' + b); return; } f.a = a; f.b = b; f.dit = R[a][b]; f.retour = ''; f.toute = 0; f.ecrit = 1; }); });
    function ordre(a, b) { var f = cles[a < b ? a + '|' + b : b + '|' + a]; return f && f.a !== a && !f.retour ? [b, a] : [a, b]; }
    function raison(a, b) { var f = cles[a < b ? a + '|' + b : b + '|' + a]; return !f ? '' : f.a === a ? f.dit : f.retour || f.dit; }
    // de quel côté se range y, vu de x : vient (d'où ça vient), sert (à quoi ça sert), essai (à essayer), pareil (ça ressemble à)
    function cote(x, y, f) {
      var A = T[x], B = T[y]; if (f.suite) return f.de === y ? 'vient' : 'sert'; if (f.avant) return f.avant === y ? 'vient' : 'sert';
      if (A.sorte === 'question' || B.sorte === 'question') return B.forme === 'essai' || B.forme === 'jeu' && A.sorte === 'question' ? 'essai' : 'pareil';
      if (B.forme === 'essai') return A.forme === 'essai' ? 'pareil' : 'essai'; if (B.forme === 'jeu') return A.forme === 'jeu' ? 'pareil' : A.forme === 'gens' ? 'sert' : 'essai';
      if (B.forme === 'gens') return 'vient'; if (B.forme === 'idee') return A.forme === 'essai' || A.sorte === 'carte' || A.sorte === 'regard' ? 'vient' : A.forme === 'idee' || A.sorte === 'histoire' && !f.sert ? 'pareil' : 'sert';
      return A.forme === 'histoire' ? 'pareil' : A.forme === 'gens' ? 'sert' : A.forme === 'jeu' || A.forme === 'essai' || A.forme === 'idee' && B.sorte === 'histoire' && !f.sert ? 'pareil' : A.forme === 'idee' ? 'sert' : 'vient';
    }
    var COTES = ['vient', 'sert', 'essai', 'pareil'], rangs = {}, HAUT = { lyc: 1, sup: 2 };
    function voisines(id, petit) {
      var k = id + (petit ? '-' : '+'); if (rangs[k]) return rangs[k];
      return rangs[k] = V[id].filter(function (v) { return v.vers !== 'moi' && v.vers[0] !== 'd'; }).map(function (v) { var B = T[v.vers], n = V[v.vers].length; return { id: v.vers, cote: cote(id, v.vers, v.fil), dit: raison(id, v.vers), note: (v.fil.force || 50) + 24 / n - (B.sorte === 'savoir' ? (HAUT[B.niv] || 0) * (petit ? 45 : 8) : 0) }; }).sort(function (a, b) { return b.note - a.note || (a.id < b.id ? -1 : 1); });
    }
    // d'abord la meilleure de chaque côté, puis la deuxième… : on voit ainsi les quatre places. Une troisième seulement s'il reste du vide. tour : la page suivante de voisines
    function autour(id, combien, petit, tour) {
      var l = voisines(id, petit), pages = [], reste = l.slice();
      while (reste.length) { var page = [], pris = {}, i, c; for (i = 0; i < 3 && page.length < (i < 2 ? combien : Math.min(combien, 5)); i++) COTES.forEach(function (c) { if (page.length >= (i < 2 ? combien : Math.min(combien, 5))) return; var v = reste.filter(function (x) { return x.cote === c && page.indexOf(x) < 0; })[0]; if (v && (pris[c] || 0) <= i) { pris[c] = (pris[c] || 0) + 1; page.push(v); } }); reste = reste.filter(function (x) { return page.indexOf(x) < 0; }); pages.push(page); }
      var r = pages.length ? pages[(tour || 0) % pages.length].slice().sort(function (a, b) { return COTES.indexOf(a.cote) - COTES.indexOf(b.cote) || b.note - a.note; }) : []; r.pages = pages.length; return r;
    }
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
        suite = []; ici.forEach(function (e) { P[e].forEach(function (v) { if (!vu[v]) { vu[v] = 1; suite.push(v); } }); }); var l = dansLes(suite), n = ici[0] === de ? l.length : 4 - r.length;
        if (l.length) { i = n < l.length ? tour % l.length : 0; r = r.concat(l.slice(i).concat(l.slice(0, i)).slice(0, n)); } ici = suite;
      }
      return r;
    }
    return { raison: raison, ordre: ordre, voisines: voisines, autour: autour, perdus: perdus, cartesDuJeu: cartesDuJeu, etoiles: T, fils: F, voisins: V, fil: fil, etoile: etoile, entre: function (a, b) { return cles[a < b ? a + '|' + b : b + '|' + a]; }, chemin: chemin };
  }
  if (typeof module === 'object') module.exports = reseau; if (typeof window === 'object') window.reseau = reseau;
})();
