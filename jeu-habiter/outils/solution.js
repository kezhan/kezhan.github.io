/* Le prochain bon geste, et un geste de travers : pour verifier.js et jouer.js, jamais chargé par la page.
 * { p, z } : poser la pièce p sur l'endroit z ; { b } : le énième bouton. */
'use strict';
const V = require('../situations.js'), P = require('../compte.js'), T = V.trieurs, TRI = { quatre: T.PART, carte: T.RAISON };
const tri = x => TRI[x.id], un = l => l.findIndex(q => !q), autre = (l, p, z) => { const i = un(l); return i < 0 ? null : { p: p + i, z: z + (i + 1) % l.length }; };
exports.coup = function (x, e) {
  const o = e.o;
  if (tri(x) && o.trier) { for (const z of ['z0', 'z1', 'z2']) { const c = JSON.parse(JSON.stringify(e)); if (typeof x.poser(c, 'carte', z, { dire() {}, bruit() {} }) !== 'string' && c.i > e.i) return { p: 'carte', z }; } return null; }
  switch (x.id) {
    case 'voir': return o.goutte ? { b: 0 } : { p: 'p' + un(e.mis), z: 'z' + un(e.mis) };
    case 'poser': return e.ou >= 0 && !e.k ? { b: 0 } : { p: 'v', z: !e.vus[1] ? 'z1' : 'z0' };
    case 'carrefour': return e.ou >= 0 && !e.k ? { b: 0 } : { p: 'm', z: e.vus[3] < 0 ? 'z3' : 'z0' };
    case 'jumeaux': return o.pont && !e.a[0][0] && !e.a[1][0] || o.egal && !e.a[1][0] ? { p: 'pont', z: 'z1' } : { b: 0 };
    case 'rue': return o.noms ? { p: 'n' + un(e.noms), z: 'r' + un(e.noms) } : { p: 'p' + un(e.mis), z: 'h' + un(e.mis) };
    case 'lyon': return o.temps ? { b: 0 } : { p: 'camp', z: 'z0' };
    case 'tuyaux': return o.ouvrir ? { b: 0 } : { p: 'p' + un(e.mis), z: 'z' + un(e.mis) };
    case 'eco': return o.plan === 1 ? [{ p: 'A', z: 's2' }, { p: 'A', z: 's7' }, { p: 'N', z: 's0' }, { p: 'N', z: 's10' }][e.l.filter(Boolean).length] : { b: 0 };
    case 'gois': return { b: 0 };
    case 'marseille': return e.ou >= 0 && !e.k ? { b: 0 } : { p: 'b', z: 'z' + un(e.vus) };
    case 'cent': return e.sur ? { b: 0 } : { b: e.v >= 11 ? 3 : e.v >= 10 ? 1 : 0 };
    case 'chateau': return { b: 0 };
    case 'noms': return { p: 'n' + un(e.mis), z: 'z' + un(e.mis) };
    case 'adret': return e.ou >= 0 && !e.k ? { b: 0 } : { p: 'c', z: 'z' + un(e.vus) };
    case 'lapaz': return { b: 0 };
    case 'quatre': return { b: un(e.vus) };
  }
};
// un geste de travers : le jeu doit donner un conseil, sans rien changer
exports.travers = function (x, e) {
  const o = e.o;
  if (tri(x) && o.trier) { const b = exports.coup(x, e); return b && { p: 'carte', z: b.z === 'z0' ? 'z1' : 'z0' }; }
  switch (x.id) {
    case 'voir': return o.goutte ? null : autre(e.mis, 'p', 'z');
    case 'poser': case 'carrefour': case 'marseille': case 'adret': { const i = e.vus.findIndex(v => x.id === 'carrefour' ? v >= 0 : v); return i < 0 || e.k < 1 ? null : { p: { poser: 'v', carrefour: 'm', marseille: 'b', adret: 'c' }[x.id], z: 'z' + i }; }
    case 'jumeaux': return o.egal && !e.a[1][0] ? { p: 'pont', z: 'z0' } : null;
    case 'rue': return o.noms ? autre(e.noms, 'n', 'r') : autre(e.mis, 'p', 'h');
    case 'lyon': return e.ou ? null : { p: 'camp', z: 'z1' };
    case 'tuyaux': return o.ouvrir ? null : autre(e.mis, 'p', 'z');
    case 'eco': return o.plan === 1 && e.l[2] ? { p: 'N', z: 's2' } : null;
    case 'gois': return P.passe(e.h) ? null : { b: 1 };
    case 'cent': return e.v ? null : { b: 3 };
    case 'noms': return autre(e.mis, 'n', 'z');
  }
  return null;
};
