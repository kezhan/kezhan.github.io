/* La sauvegarde de tout : joueurs, points, livres de comptes, parties de tous les jeux, Académia et l'Île aux Mots compris.
 *   Sauvegarde.paquet()            tout ce que ce navigateur garde, prêt à écrire dans un fichier .json
 *   Sauvegarde.lire(texte)         un fichier relu : { date, noms, donnees, tout }, ou null si ce n'en est pas un
 *   Sauvegarde.reprendre(p)        remplace tout (promesse) ; l'état d'avant est d'abord rangé dans l'historique, on peut donc revenir en arrière
 *   Sauvegarde.historique()        les copies automatiques (promesse) : une par jour de jeu, 7 jours ; puis une par semaine, 10 semaines ; puis une par mois, deux ans
 *   Sauvegarde.noter(sorte)        range une copie ; joueurs.js le fait une fois par jour, au premier jeu ouvert
 * L'historique est dans la base du navigateur (IndexedDB) : il ne prend pas la place des parties, mais il disparaît avec elles si l'appareil efface tout. Seul le fichier protège de cela. */
(function (g) {
  'use strict';
  var SORTE = 'joueurs-sauvegarde', BASE = 'jeux-historique', JOUR = 864e5, S = null, J = g.Joueurs; try { S = g.localStorage; } catch (e) { /* mémoire refusée */ }
  function garder(k) { return k !== 'joueurs-transit'; }
  function cles() { var l = []; for (var i = 0; i < S.length; i++) if (garder(S.key(i))) l.push(S.key(i)); return l; }
  function donnees() { var d = {}; cles().forEach(function (k) { d[k] = S.getItem(k); }); return d; }
  function noms(d) { try { return JSON.parse(d['joueurs-v1']).liste.map(function (j) { return String(j.nom); }); } catch (e) { return []; } }
  function paquet() { return { sorte: SORTE, version: 2, date: new Date().toISOString(), donnees: donnees() }; }
  function lire(t) {
    var p; try { p = typeof t === 'string' ? JSON.parse(t) : t; } catch (e) { return null; }
    if (!p || p.sorte !== SORTE || !p.donnees || typeof p.donnees !== 'object' || !noms(p.donnees).length) return null;
    return { date: p.date, noms: noms(p.donnees), donnees: p.donnees, tout: p.version >= 2 };      // version 1 : sans Académia ni l'Île aux Mots, qu'on laisse alors comme elles sont
  }
  function poser(p) {
    var avant = donnees(), k; function vaut(k) { return p.tout ? garder(k) : J.gardee(k); }
    function vider(f) { cles().forEach(function (k) { if (f(k)) S.removeItem(k); }); }
    try { vider(vaut); for (k in p.donnees) if (vaut(k) && typeof p.donnees[k] === 'string') S.setItem(k, p.donnees[k]); return true; }
    catch (e) { vider(garder); for (k in avant) S.setItem(k, avant[k]); return false; }
  }
  /* l'historique */
  function base(mode, faire) {
    return new Promise(function (oui, non) {
      var r = g.indexedDB.open(BASE, 1); r.onupgradeneeded = function () { r.result.createObjectStore('copies', { keyPath: 't' }); }; r.onerror = function () { non(r.error); };
      r.onsuccess = function () { var b = r.result, t = b.transaction('copies', mode), q = faire(t.objectStore('copies')); t.oncomplete = function () { b.close(); oui(q && q.result); }; t.onerror = t.onabort = function () { b.close(); non(t.error); }; };
    });
  }
  // quelles copies garder : la plus récente de chaque jour (7), de chaque semaine (10), de chaque mois (24)
  function trier(ts, maintenant) {
    var pris = {}, bon = {}; function un(t, cle) { if (!pris[cle]) { pris[cle] = 1; bon[t] = 1; } }
    ts.slice().sort(function (a, b) { return b - a; }).forEach(function (t) { var age = (maintenant - t) / JOUR, d = new Date(t); if (age < 8) un(t, 'j' + d.toDateString()); if (age < 70) un(t, 's' + Math.floor((t / JOUR + 3) / 7)); if (age < 730) un(t, 'm' + d.getFullYear() + '-' + d.getMonth()); });
    return ts.filter(function (t) { return bon[t]; });
  }
  function noter(sorte) {
    var d = donnees(), t = Date.now(); if (!noms(d).length) return Promise.resolve(false);
    return base('readwrite', function (s) { s.put({ t: t, s: sorte || 'jour', d: d }); }).then(function () { return base('readonly', function (s) { return s.getAll(); }); }).then(function (l) {
      var jour = l.filter(function (x) { return x.s === 'jour'; }).map(function (x) { return x.t; }), avant = l.filter(function (x) { return x.s !== 'jour'; }).map(function (x) { return x.t; }).sort(function (a, b) { return b - a; }), bon = trier(jour, t).concat(avant.slice(0, 3));
      return base('readwrite', function (s) { l.forEach(function (x) { if (bon.indexOf(x.t) < 0) s.delete(x.t); }); });
    }).then(function () { return true; });
  }
  function historique() { return base('readonly', function (s) { return s.getAll(); }).then(function (l) { return l.sort(function (a, b) { return b.t - a.t; }).map(function (x) { return { sorte: SORTE, version: 2, date: new Date(x.t).toISOString(), quoi: x.s, donnees: x.d }; }); }); }
  function reprendre(p) { p = p.tout === undefined ? lire(p) : p; if (!p) return Promise.resolve(false); return noter('avant').catch(function () { /* sans historique */ }).then(function () { return poser(p); }); }
  g.Sauvegarde = { paquet: paquet, lire: lire, reprendre: reprendre, historique: historique, noter: noter, trier: trier, noms: noms, possible: !!S };
})(window);
