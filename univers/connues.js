/* Les étoiles que l'enfant connaît déjà : elles brillent. On ne fait que lire la mémoire des jeux ; rien n'est écrit ici.
 * CONNUES(reseau) rend { on: { étoile: 1 }, points: ce que Joueurs.parJeu rend, album, gagnees: ses cartes }. */
window.CONNUES = function (X) {
  'use strict';
  var J = window.Joueurs || {}, T = X.etoiles, V = X.voisins, on = {}, moi = null, points = {}, album = {}, vus = {}, faits = {}, evo, gagnees;
  function lire(k) { try { var v = JSON.parse(localStorage.getItem(k)); return v && typeof v === 'object' ? v : {}; } catch (e) { return {}; } }
  try { moi = J.actif ? J.actif() : null; if (moi && J.parJeu) points = J.parJeu(moi.id) || {}; } catch (e) { /* sans joueur */ }
  if (moi) album = lire('cartes-album-' + moi.id); vus = lire('notions-v1').vus || {}; evo = album.evo || {}; gagnees = album.cartes || {};
  ((window.Notions || {}).notions || []).forEach(function (n) { n.cases.forEach(function (c, i) { if (i < (evo[n.id] || 0)) vus[c.id] = 1; }); });
  [['h:', 'origines-v1'], ['n:', 'notes-v1'], ['p:', 'philo-v1'], ['r:', 'regards-v1'], ['l:', 'recits-v1'], ['m:', 'musiques-v1'], ['o:', 'oeuvres-v1'], ['t:', 'scene-v1'], ['k:', 'decouvertes-v1'], ['v:', 'films-v1']].forEach(function (x) { var f = lire(x[1]).faits || {}; Object.keys(f).forEach(function (k) { if (f[k]) faits[x[0] + k] = 1; }); });
  Object.keys(lire('defis-v1').faits || {}).forEach(function (k) { faits['f:' + k.split(' ').pop()] = 1; });
  var notes = lire('labo-maison-journal').notes; if (Array.isArray(notes)) notes.forEach(function (n) { if (n && n.i) faits['x:' + n.i] = 1; });
  [album.objets, album.trouves].forEach(function (o) { if (o && typeof o === 'object') Object.keys(o).forEach(function (k) { if (o[k] > 0) faits['b:' + k] = 1; }); });      // un objet essayé en 3D, ou touché dans Académia
  Object.keys(T).forEach(function (i) { var e = T[i], k = i.slice(2); if (faits[i] || e.sorte === 'jeu' && points[k] && points[k].points > 0 || e.sorte === 'savoir' && vus[k] || e.carte && gagnees[e.carte]) on[i] = 1; });
  Object.keys(T).forEach(function (i) { if (T[i].sorte === 'domaine' && V[i].some(function (v) { return on[v.vers]; })) on[i] = 1; });
  return { on: on, moi: moi, points: points, album: album, gagnees: gagnees };
};
