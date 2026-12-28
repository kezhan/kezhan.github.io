// Où en est chaque carte, et ce que son étape change : ses mots, son image, ses PV, la force de son pouvoir. Les étapes sont dans evolutions.js.
// Gardé dans l'album de l'enfant : evo = { <savoir>: étapes comprises, <carte>: étape de vie }. Une étape atteinte ne se perd jamais.
window.Evoluer = (function () {
  'use strict';
  var A = window.Album, E = window.EVOLUTIONS, BASE = {}, SAVOIRS = {};
  window.Notions.notions.forEach(function (n) { if (E.savoirs[n.id]) SAVOIRS[n.id] = n; });
  CARTES.forEach(function (c) { BASE[c.id] = JSON.parse(JSON.stringify(c)); });
  function vie(id) { return E.vies[id] || E.temps[id] || null; }
  function borne(n, max) { n = Math.floor(+n); return n > 0 ? Math.min(n, max) : 0; }
  function ou(id) { var e = A.lire().evo, m = SAVOIRS[id] ? SAVOIRS[id].cases.length : vie(id) ? vie(id).etapes.length - 1 : 0; return borne(e && typeof e === 'object' ? e[id] : 0, m); }
  // la carte telle qu'elle serait à cette étape
  function a(id, n) {
    var c = Object.assign({}, BASE[id]), v = vie(id), e = v && v.etapes[n];
    if (e) {
      ['nom', 'stat', 'attaque', 'decrit', 'fait', 'source'].forEach(function (k) { if (e[k] && (k !== 'attaque' || c.pv)) c[k] = e[k]; });
      c.surnom = e.titre; c.question = { q: e.q[0], bonne: e.q[1], fausses: e.q.slice(2) }; c.image = e.image || id + '-' + n; c.etage = [n, v.etapes.length];
      if (c.pv) c.pv = Math.min(9999, Math.round(c.pv * (1 + 0.25 * n) / 100) * 100); if (c.pv && !n) c.pv = BASE[id].pv;
    }
    Object.keys(E.savoirs).forEach(function (s) {
      var f = E.savoirs[s].pouvoirs[id], x; if (!f || !n) return;
      x = f[Math.min(n, f.length) - 1]; c.etage = [n - 1, f.length]; c.effet = {}; c.effet[Object.keys(BASE[id].effet)[0]] = x;
      c.nom = c.nom.replace(/([+×−]).*$/, '$1' + A.nombre(x));
    });
    return c;
  }
  function savoirDe(id) { return Object.keys(E.savoirs).filter(function (s) { return E.savoirs[s].pouvoirs[id]; })[0]; }
  function appliquer() { CARTES.forEach(function (c) { var s = savoirDe(c.id), n = c.numero, x = vie(c.id) ? a(c.id, ou(c.id)) : s ? a(c.id, ou(s)) : BASE[c.id]; Object.keys(c).forEach(function (k) { delete c[k]; }); Object.assign(c, x); c.numero = n; }); }
  function monter(id) {
    var al = A.lire(), n = ou(id) + 1; if (!al.evo || typeof al.evo !== 'object' || Array.isArray(al.evo)) al.evo = {};
    al.evo[id] = n; A.ecrire(al); appliquer(); return n;
  }
  function nomEtape(g) { var p = g.split(':'), c = SAVOIRS[p[0]].cases.filter(function (x) { return x.id === p[1]; })[0]; return '« ' + c.nom + ' », dans ' + SAVOIRS[p[0]].nom.replace(/^L/, 'l'); }
  function lien(c) { var s = c.gagne && !A.lire().cartes[c.id] ? c.gagne.split(':')[0] : savoirDe(c.id); return s ? 'evolution.html#' + s : vie(c.id) ? 'evolution.html#' + c.id : ''; }
  appliquer(); document.addEventListener('joueur', appliquer);
  return { savoirs: SAVOIRS, vie: vie, ou: ou, a: a, monter: monter, nomEtape: nomEtape, lien: lien, appliquer: appliquer };
})();
