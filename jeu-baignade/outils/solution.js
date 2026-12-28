/* Le prochain bon geste, et un geste de travers : pour verifier.js et jouer.js, jamais chargé par la page.
 * { p, z } : poser la pièce p sur l'endroit z ; { b } : le énième bouton ; { g } : toucher cette partie du dessin. */
'use strict';
const V = require('../situations.js'), un = l => l.findIndex(q => !q);
exports.coup = function (x, e) {
  const o = e.o;
  switch (x.id) {
    case 'main': return { p: 'p' + e.i, z: 'z' + e.i };
    case 'seul': return { p: 'carte', z: 'z' + V.CAS[e.l[e.i]][1] };
    case 'bain': return { p: 'tel', z: 'panier' };
    case 'flotte': return { p: 'p' + un(e.vus), z: 'eau' };
    case 'petit': return o.marche ? { b: 0 } : { p: 'g', z: 'z' + un(e.m) };
    case 'etoile': return { b: 0 };
    case 'garde': return { p: 'b', z: 'z3' };
    case 'nager': return o.va ? { b: 0 } : { p: 'p' + e.i, z: 'eau' };
    case 'drapeaux': return o.zone ? { p: 'f' + (e.m[0] || e.m[1] ? 1 : 0), z: 'z' + un(e.m) } : { b: V.JOURS[e.l[e.i]].b };
    case 'ou': return o.demande ? { g: 'adulte' } : { p: 's', z: 'z0' };
    case 'courant': return o.nager ? { b: un(e.n) } : { p: 'b', z: 'z' + un(e.vus) };
    case 'riviere': return o.choisir ? { p: 's', z: 'z2' } : { p: 'f', z: 'z' + un(e.vus) };
    case 'secours': return o.lancer ? { p: 'bouee', z: 'lui' } : { b: 1 };
    case 'gilet': return o.fermer ? { b: 0 } : { p: 'g1', z: 'lui' };
    case 'appel': return o.parler ? { p: 'c' + un(e.m), z: 'tel' } : { g: 'k' + '112'[e.n.length] };
  }
};
// un geste de travers : le jeu doit donner un conseil, sans rien changer
exports.travers = function (x, e) {
  const o = e.o;
  switch (x.id) {
    case 'main': return e.i < 4 ? { p: 'p' + (e.i + 1), z: 'z' + e.i } : null;
    case 'seul': return { p: 'carte', z: 'z' + (V.CAS[e.l[e.i]][1] + 2) % 5 };
    case 'bain': return { p: 'tel', z: 'main' };
    case 'petit': { const i = e.m.findIndex(v => v); return o.marche || i < 0 ? null : { p: 'g', z: 'z' + i }; }
    case 'garde': return { p: 'b', z: 'z0' };
    case 'nager': return !o.va && e.i < 3 ? { p: 'p' + (e.i + 1), z: 'eau' } : null;
    case 'drapeaux': { const i = e.m.findIndex(v => v); return o.zone ? i < 0 ? null : { p: 'f1', z: 'z' + i } : { b: (V.JOURS[e.l[e.i]].b + 1) % 3 }; }
    case 'ou': return o.demande ? { g: 'mer' } : { p: 's', z: 'z1' };
    case 'courant': { const i = e.vus.findIndex(v => v); return o.nager || i < 0 ? null : { p: 'b', z: 'z' + i }; }
    case 'riviere': { const i = e.vus.findIndex(v => v); return o.choisir ? { p: 's', z: 'z0' } : i < 0 ? null : { p: 'f', z: 'z' + i }; }
    case 'secours': return o.lancer ? { p: 'caillou', z: 'lui' } : { b: 0 };
    case 'gilet': return o.fermer ? null : { p: 'g2', z: 'lui' };
    case 'appel': return o.parler ? { p: 'c3', z: 'tel' } : null;
  }
  return null;
};
