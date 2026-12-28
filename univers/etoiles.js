/* Les étoiles qui viennent des jeux : petites histoires, défis, expériences, notes, questions, regards, grands récits, films. Rien n'est recopié ici : on lit leurs fichiers, et un fichier absent ne casse rien.
 * SAVOIRS.lire(sources) rend { etoiles: [{ id, sorte, forme, nom, dom, niv, texte: [court, long], lien, ... }], fils: [[a, b, raison, raison au retour, option]] }.
 * id : h: histoire (jeu-origines), f: défi à faire (jeu-defi), x: expérience (jeu-experiences), n: note à fabriquer (jeu-notes), p: question (jeu-philo), r: regard (jeu-regards), l: grand récit (jeu-recits), m: grande musique (jeu-grandes-musiques/toile.js), o: grande œuvre (jeu-grandes-oeuvres/toile.js), t: théâtre, danse ou cinéma (jeu-scene/toile.js), k: grande découverte (jeu-decouvertes/toile.js), b: objet en volume (cartes/objets/ : donnees.js, toile.js, liens.js), v: film (jeu-films/liste.js ; sa sorte est « histoire », avec film: true).
 * forme, reconnaissable sans la couleur : idee (rond), essai (hexagone), histoire (bulle), gens (arche), jeu (carré). */
(function (racine) {
  'use strict';
  var FAM = { temps: 2, table: 9, parole: 3, ecole: 0, rue: 5, voyage: 7 };                       // la famille d'une histoire, dans les dix domaines de joueurs/liens.js
  var MAT = { musique: 8, nature: 4, physique: 4, maths: 2, mots: 3, arts: 8, corps: 9, cuisine: 9, monde: 6, famille: 9 };
  function lire(S) {
    var E = [], F = [], noms = S.noms || {};
    function e(id, sorte, forme, nom, dom, niv, court, long, lien, plus) { var x = { id: id, sorte: sorte, forme: forme, nom: nom, dom: dom, niv: niv, texte: [court, long || court], dit: court, lien: lien }; Object.keys(plus || {}).forEach(function (k) { x[k] = plus[k]; }); E.push(x); }
    function f(a, b, dit, retour, o) { F.push([a, b, dit, retour, o || {}]); }
    function jeu(d) { return noms[d] || ''; }
    if (S.histoires) {
      S.histoires.L.forEach(function (h) { e('h:' + h.id, 'histoire', 'histoire', h.nom, FAM[h.fam], h.niv, h.c, h.l + (h.doute ? ' ' + h.doute : ''), '../jeu-origines/#' + h.id, { question: h.etonne, essai: S.histoires.ESSAIS[h.id] || '' }); });
      S.histoires.LIENS.forEach(function (k) { f('h:' + k[0], (S.histoires.un(k[1]) ? 'h:' : 'j:') + k[1], k[2], '', { force: 90 }); });
    }
    if (S.defis) S.defis.liste.forEach(function (d) {
      var a = 'f:' + d.i, cr = d.cr || [], li = d.li || []; e(a, 'defi', 'essai', d.n, MAT[d.m], 5, d.e, d.e + ' ' + d.x[0], '../jeu-defi/#' + d.i, { question: d.q, livre: li[0] || '' });
      if (li[1]) f(a, 's:' + li[1], li[0], '', { force: 95, toute: 1 });
      if (cr[0] === 'jeu-notes' && cr[2]) f(a, 'n:' + cr[2], 'Pour aller plus loin : ' + bas(cr[1]) + '.', 'Pour commencer plus simplement : ' + bas(d.n) + '.', { force: 70, toute: 1 });
      else if (cr[0] === 'jeu-experiences' && cr[2]) f(a, 'x:' + cr[2], 'Pour aller plus loin : ' + bas(cr[1]) + '.', 'Un petit défi de la même famille : ' + bas(d.n) + '.', { force: 70, toute: 1 });
      else if (jeu(cr[0])) f(a, 'j:' + cr[0], 'Après ce défi, dans « ' + jeu(cr[0]) + ' » : ' + bas(cr[1]) + '.', 'À faire en vrai : ' + bas(d.n) + '.', { force: 45, toute: 1 });
    });
    (S.experiences || []).forEach(function (x) { var a = 'x:' + x.i; e(a, 'experience', 'essai', x.n, 4, 6, x.p[0], x.p[0] + ' ' + x.p[1], '../jeu-experiences/#' + x.i, { question: x.q });
      if (x.j && jeu(x.j[0])) f(a, 'j:' + x.j[0], 'Après l’expérience, passe à « ' + jeu(x.j[0]) + ' ».', 'À essayer à la maison : « ' + x.n + ' ».', { force: 45, toute: 1 }); });
    (S.notes || []).forEach(function (n) { if (!n.id) return; e('n:' + n.id, 'note', 'essai', n.titre, 8, 6, n.but, n.but + ' Il te faut : ' + n.materiel.slice(0, 3).join(', ') + '.', '../jeu-notes/#' + n.id); f('n:' + n.id, 'j:jeu-notes', '« ' + n.titre + ' » se fabrique pas à pas dans « La note en vrai ».', '', { force: 45, toute: 1 }); });
    ((S.philo || {}).liste || []).forEach(function (q) { e('p:' + q.id, 'question', 'idee', q.titre, 9, q.niv + 2, q.retiens, q.retiens + ' On peut penser : ' + q.dit1 + ' Ou bien : ' + q.dit2, '../jeu-philo/#' + q.id, { question: q.titre });
      f('p:' + q.id, 'j:jeu-philo', '« ' + q.titre + ' » se discute au carrefour des questions.', '', { force: 40, toute: 1 }); });
    if (S.regards) S.regards.L.concat(S.regards.M).forEach(function (r) { e('r:' + r.id, 'regard', 'histoire', r.nom, 8, r.niv + 2, r.bravo, (r.ou ? r.ou + ', ' + r.quand.charAt(0).toLowerCase() + r.quand.slice(1) + '. ' : '') + r.pourquoi, '../jeu-regards/#' + r.id, { image: '../jeu-regards/vignettes/' + r.id + '.webp' });
      f('r:' + r.id, 'j:jeu-regards', '« ' + r.nom + ' » : une façon de voir à essayer dans l’atelier des mille regards.', '', { force: 40, toute: 1 });
      if (r.lien && jeu(r.lien[0])) f('r:' + r.id, 'j:' + r.lien[0], 'Pour continuer, dans « ' + jeu(r.lien[0]) + ' » : ' + bas(r.lien[2]) + '.', 'Une façon de voir qui va avec ce jeu : « ' + r.nom + ' ».', { force: 45, toute: 1 }); });
    if (S.recits) { S.recits.L.forEach(function (r) { var t = S.recits.RESUME[r.id]; e('l:' + r.id, 'recit', 'histoire', r.nom, 3, r.niv, t[0], t[1], '../jeu-recits/#' + r.id, { image: '../jeu-recits/vignettes/' + r.id + '.webp' }); f('l:' + r.id, 'j:jeu-recits', '« ' + r.nom + ' » se vit, puis se lit et se dit, dans « Entre dans l’histoire ».', '', { force: 40, toute: 1 }); });
      S.recits.LIENS.forEach(function (k) { f('l:' + k[0], S.recits.un(k[1]) ? 'l:' + k[1] : k[1], k[2], '', { force: 90 }); }); }
    if (S.musiques) { S.musiques.L.forEach(function (m) { var t = S.musiques.RESUME[m.id]; e('m:' + m.id, 'musique', 'histoire', m.nom, 8, m.niv, t[0], t[1], '../jeu-grandes-musiques/#' + m.id, { image: '../jeu-grandes-musiques/vignettes/' + m.id + '.webp' }); f('m:' + m.id, 'j:jeu-grandes-musiques', '« ' + m.nom + ' » s’écoute, se dirige et se joue dans « Les grandes musiques ».', '', { force: 40, toute: 1 }); });
      S.musiques.LIENS.forEach(function (k) { f('m:' + k[0], S.musiques.un(k[1]) ? 'm:' + k[1] : k[1], k[2], '', { force: 90 }); }); }
    if (S.oeuvres) { S.oeuvres.L.forEach(function (m) { var t = S.oeuvres.RESUME[m.id]; e('o:' + m.id, 'oeuvre', 'histoire', m.nom, 8, m.niv, t[0], t[1], '../jeu-grandes-oeuvres/#' + m.id, { image: '../jeu-grandes-oeuvres/vignettes/' + m.id + '.webp' }); f('o:' + m.id, 'j:jeu-grandes-oeuvres', '« ' + m.nom + ' » se cherche à la loupe et se refait dans « Les grandes œuvres ».', '', { force: 40, toute: 1 }); });
      S.oeuvres.LIENS.forEach(function (k) { f('o:' + k[0], S.oeuvres.un(k[1]) ? 'o:' + k[1] : k[1], k[2], '', { force: 90 }); }); }
    if (S.decouvertes) { S.decouvertes.L.forEach(function (m) { var t = S.decouvertes.RESUME[m.id]; e('k:' + m.id, 'decouverte', 'essai', m.nom, 4, m.niv, t[0], t[1], '../jeu-decouvertes/#' + m.id, { image: '../jeu-decouvertes/vignettes/' + m.id + '.webp' }); f('k:' + m.id, 'j:jeu-decouvertes', '« ' + m.nom + ' » se refait avec les mains dans « Les grandes découvertes ».', '', { force: 40, toute: 1 }); });
      S.decouvertes.LIENS.forEach(function (k) { f('k:' + k[0], S.decouvertes.un(k[1]) ? 'k:' + k[1] : k[1], k[2], '', { force: 90 }); }); }
    if (S.scene) { S.scene.L.forEach(function (m) { var t = S.scene.RESUME[m.id]; e('t:' + m.id, 'scene', 'histoire', m.nom, 8, m.niv, t[0], t[1], '../jeu-scene/#' + m.id, { image: '../jeu-scene/vignettes/' + m.id + '.webp' }); f('t:' + m.id, 'j:jeu-scene', '« ' + m.nom + ' » se joue pour de vrai dans « La scène ».', '', { force: 40, toute: 1 }); });
      S.scene.LIENS.forEach(function (k) { f('t:' + k[0], S.scene.un(k[1]) ? 't:' + k[1] : k[1], k[2], '', { force: 90 }); }); }
    if (S.objets && S.toileObjets) { var fam = S.toileObjets.FAMILLES; S.objets.forEach(function (l) { l.etapes.forEach(function (o, i) { var g = fam[l.id] || [5, 5], b = 'b:' + o.id;
      e(b, 'objet', 'histoire', o.nom, g[0], g[1] + Math.floor(i / 2), o.apporte, o.apporte + ' ' + o.fait, '../cartes/objets.html#' + o.id, { quand: o.quand, quoi: 'Un objet à essayer en 3D', image: '../cartes/images/objet-' + o.id + '.webp' });
      if (i) f('b:' + l.etapes[i - 1].id, b, o.apporte, 'Un pas avant : ' + l.etapes[i - 1].apporte.charAt(0).toLowerCase() + l.etapes[i - 1].apporte.slice(1), { force: 85, avant: 'b:' + l.etapes[i - 1].id }); }); });
      S.toileObjets.FILS.forEach(function (k) { f('b:' + k[0], k[1], k[2], '', { force: 90 }); });
      ((S.liensObjets || {}).liens || []).forEach(function (k) { if (k[1].indexOf('g:') === 0) f('b:' + k[0], k[1], k[2], '', { force: 80 }); }); }
    var films = S.films || (S.sansFilms ? null : racine.FilmsJours);
    if (films) films.L.forEach(function (v) { e('v:' + v.id, 'histoire', 'histoire', v.nom, v.dom, v.niv, v.texte[0], v.texte[1], '../jeu-films/#' + v.id, { film: true, image: '../jeu-films/affiches/' + v.id + '.webp' }); f('v:' + v.id, 'j:jeu-films', '« ' + v.nom + ' » est un film où tu agis, dans la salle de tous les jours du petit cinéma.', '', { force: 40, toute: 1 }); });
    return { etoiles: E, fils: F };
  }
  // une phrase qui continue : la première lettre redevient petite, sauf pour un nom propre
  function bas(t) { t = String(t || '').replace(/[.]$/, ''); return /^(Noël|Frère|Orion)/.test(t) ? t : t.charAt(0).toLowerCase() + t.slice(1); }
  var O = { lire: lire }; if (typeof module === 'object' && module.exports) module.exports = O; else racine.SAVOIRS = O;
})(this);
