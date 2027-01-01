/* Le prochain bon geste, et un geste de travers : pour verifier.js et jouer.js, jamais chargé par la page.
 * { p, z } : poser la pièce p sur l'endroit z ; { g } : toucher ; { b } : le énième bouton. */
'use strict';
const V = require('../situations.js'), P = require('../compte.js'), T = V.trieurs, TRI = { bonne: T.BONNE, qui: T.QUI, symboles: T.SYMB, croire: T.CROIRE, carte: T.CARTE };
const avis = (x, e) => ({ p: 'carte', z: 'z' + [0, 1, 0, 0, 1, 1][e.l[e.i]] });
exports.coup = function (x, e) {
  const o = e.o;
  if (TRI[x.id] && (x.id !== 'symboles' || o.trier)) { for (const z of ['z0', 'z1', 'z2', 'z3', 'z4']) { const c = JSON.parse(JSON.stringify(e)); if (typeof x.poser(c, 'carte', z, { dire() {}, bruit() {} }) !== 'string' && c.i > e.i) return { p: 'carte', z }; } return null; }
  if (x.id === 'pre') return o.plan ? { p: 'p' + [0, 1, 2][e.pre.length], z: 'pre' } : avis(x, e);
  switch (x.id) {
    case 'file': return !e.boum || o.glisse ? { b: 0 } : { p: 'b' + e.ou.indexOf(-1), z: 'f' + (3 - e.ou.indexOf(-1)) };
    case 'loi': { if (o.navette) return { p: 'texte', z: 'n' + (1 - e.tour % 2) }; const k = e.ou.filter(q => !q.mis).map(q => q.q)[0]; return { p: 'e' + k, z: 's' + k }; }
    case 'valise': return { p: 'o' + V.CHOSES.findIndex((q, i) => q[2] && !e.mis[i]), z: 'bateau' };
    case 'fenetres': return { p: 'd' + e.l[e.i], z: 'm' + e.i };
    case 'caisses': { if (o.mur) return { b: 0 }; const k = [1, 2, 2].findIndex((b, i) => e.ou[i] !== b); return { p: 'c' + k, z: 'p' + [1, 2, 2][k] }; }
    case 'urne': return o.gagne ? { g: 't' + P.gagnant(e.tas) } : e.main ? { p: 'b', z: 'j' + e.l[e.i] } : { g: 'urne' };
    case 'isoloir': return o.fermer && !e.ferme ? { p: 'rideau', z: 'bout' } : { b: 0 };
    case 'tours': { if (o.duels) return { b: e.d1 ? 1 : 0 }; const i = e.ou.indexOf(2); return { p: 'v' + i, z: 's' + P.VOIX[i][1] }; }
    case 'pont': return o.batir ? { b: 0 } : { p: o.donner ? 'd' + e.a.findIndex(Boolean) : 'd3', z: 'coffre' };
    case 'budget': return e.reste ? { p: 's', z: o.orage ? 'pont' : 'b' + (e.reste % 3) } : { g: 'r' + e.m.findIndex(Boolean) };
    case 'symboles': { const k = e.f.indexOf(-1); return { p: 'p' + k, z: 'b' + k }; }
  }
};
// un geste de travers : le jeu doit donner un conseil, sans rien changer
exports.travers = function (x, e) {
  const o = e.o;
  if (TRI[x.id] && (x.id !== 'symboles' || o.trier)) { const b = exports.coup(x, e); return b && { p: 'carte', z: b.z === 'z0' ? 'z1' : 'z0' }; }
  if (x.id === 'pre') return o.plan ? e.pre.length === 2 ? { p: 'p3', z: 'pre' } : null : { p: 'carte', z: avis(x, e).z === 'z0' ? 'z1' : 'z0' };
  if (x.id === 'loi') { const b = exports.coup(x, e); return o.navette ? { p: 'texte', z: 'n' + e.tour % 2 } : { p: b.p, z: b.z === 's0' ? 's1' : 's0' }; }
  if (x.id === 'valise') return { p: 'o1', z: 'bateau' };
  if (x.id === 'fenetres') return e.i > 4 ? null : { p: 'd' + e.l[e.i + 1], z: 'm' + e.i };
  if (x.id === 'urne' && e.main) return { p: 'b', z: 'j' + (e.l[e.i] + 1) % 3 };
  if (x.id === 'tours' && o.second && !o.duels) { const b = exports.coup(x, e); return { p: b.p, z: 's2' }; }
  if (x.id === 'symboles') return { p: 'p2', z: 'b0' };
  return null;
};
