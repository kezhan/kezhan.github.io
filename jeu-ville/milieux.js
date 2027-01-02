/* What stands in the middle of each real-life place: desks in the school, a pole in the fire station, rows of red seats in the theatre… The back of the room is in lieux3d.js.
 * milieu(genre, { s, met, W, L, K, tr, CHOSES }) → { bloque: [[x, z, half width, half depth]…], temps(dt) } ; nothing stands in the lane of the middle (|x| < .9) unless one can walk round it.
 * True: how each place is laid out (a reading table with its lamps, a queue and its ropes, boots standing ready inside the trousers). Ours: the furniture and the people. */
import { THREE } from '../joueurs/promenade3d.js';
import { G, VIF, place } from './boutiques.js?v=8';
import { enfant } from './enfant.js?v=4';
import { verre, affiche, ecrit, damier, lames } from './interieurs.js?v=6';
const { PI, sin, cos, floor, abs, hypot } = Math, BOIS = '#a8743f', BOIS2 = '#8a5c33', BLANC = '#fffaf0', ACIER = '#aab2bb', NOIR = '#2b2f3c', N = (n, f) => Array.from({ length: n }, (_, i) => f(i)), DEUX = f => [-1, 1].forEach(f);
// the floor of each place
export const SOLS = {
  danse: lames(['#dcb98c', '#e2c197', '#d5b081', '#e6c8a1']), gym: lames(['#e0a860', '#e8b46e', '#d69c54', '#edbd7b']), musee: damier('#efe6d4', '#d9cbb0'), labo: damier('#f6fafa', '#d3e8e5'), banque: damier('#eef0ea', '#b9cfc2'), station: damier('#dfe3e8', '#cdd3da'), poste: damier('#fbf3dc', '#ecd48f'),
  docteur: damier('#ffffff', '#d8eeec'), planetarium: damier('#2a2c5c', '#33366c'), mairie: damier('#f3e7dc', '#c98a72'), ecole: lames(['#d9b27a', '#dfba85', '#d1a86e', '#e4c291']), cafelangues: damier('#fbf1e2', '#d98a80'), theatre: damier('#7c1e33', '#8a2439'), cinema: damier('#2f2850', '#392f5f'), atelier: lames(['#cbbfae', '#d3c8b8', '#c2b5a2', '#d9cfc0']),
  chantier: damier('#cfc8ba', '#c6beae'), caserne: damier('#d7d9dc', '#c9ccd1'), marche: damier('#e4dccb', '#d5cbb6'), piscine: damier('#eefafc', '#a9dbe6'), biblio: lames(['#b98a5a', '#c29465', '#ae7f50', '#c99d70'])
};
const jean = ['pantalon', '#33456e'], bl = ['baskets', '#f4f2ea'], nr = ['baskets', '#33384a'], T = (peau, poil, coupe, haut, c, bas = jean, pieds = bl) => ({ peau, poil, coupe, haut: [haut, c], bas, pieds });

const LIEU = {
  // a half circle of music stands round an empty place, and a xylophone
  ecolemusique(o) {
    const { met, chaise, assis, bloc } = o, R = 2.15, C = [0, -5.6];
    met(G.c(3.1, 3.1, .02, 48), '#7a3f76', 0, .01, -4.6); met(G.c(2.95, 2.95, .026, 48), '#e6cfe4', 0, .01, -4.6);
    [-1.15, -.62, .62, 1.15].forEach((a, i) => { const x = C[0] + sin(a) * R * 1.15, z = C[1] + cos(a) * R, f = Math.atan2(C[0] - x, C[1] - z), px = x + sin(f) * .62, pz = z + cos(f) * .62; chaise(x, z, f, '#7a5cc4'); met(G.c(.014, .014, 1, 8), NOIR, px, .5, pz); N(3, k => met(G.b(.02, .02, .3), NOIR, px + cos(k * 2.1) * .12, .03, pz + sin(k * 2.1) * .12, 0, -k * 2.1 + PI / 2)); const g = G.b(.46, .32, .02); g.rotateX(-.35); g.rotateY(f + PI); met(g, NOIR, px, 1.08, pz); const p = G.b(.4, .27, .012); p.rotateX(-.35); p.rotateY(f + PI); met(p, '#fffdf6', px - sin(f) * .02, 1.1, pz - cos(f) * .02); if (i === 1) assis(T(2, 0, 'couettes', 'tshirt', '#f0b429'), 1.25, x, z, f); if (i === 3) assis(T(3, 0, 'boucles', 'pull', '#2f8f83'), 1.35, x, z, f); });
    // the xylophone: eight bars, the longest gives the lowest note
    const X = 3, Z = -2.1; DEUX(k => { met(G.b(1.3, .05, .05), BOIS2, X, .8, Z + k * .17, 0, -k * .11); DEUX(q => met(G.b(.05, .8, .05), BOIS2, X + q * .58, .4, Z + k * (q < 0 ? .24 : .11))); }); N(8, i => { const l = .66 - i * .046; met(G.b(.12, .03, l), ['#d6342c', '#f28a3c', '#f6d23c', '#58a65c', '#2f8f83', '#3f78cf', '#7a5cc4', '#e2543b'][i], X - .53 + i * .15, .845, Z); DEUX(k => met(G.s(.014), ACIER, X - .53 + i * .15, .865, Z + k * l * .36)); }); DEUX(k => { met(G.c(.009, .009, .36, 6), BOIS, X + k * .12, .9, Z + .05, PI / 2, k * .3); met(G.s(.032), '#fffaf0', X + k * .17, .9, Z - .12); }); bloc(X, Z, .68, .34);
  },
  // two free-standing barres, mats, the five feet positions are on the floor at the back
  danse(o) {
    const { met, debout, bloc, rond } = o; DEUX(k => { const x = k * 2.2; [-2.3, -5.3].forEach(z => { met(G.c(.03, .03, 1.05, 12), BLANC, x, .52, z); met(G.b(.5, .04, .08), BLANC, x, .02, z); }); [.78, 1.05].forEach(y => met(G.c(.026, .026, 3.3, 14), BOIS, x, y, -3.8, PI / 2)); bloc(x, -3.8, .14, 1.65); });
    debout(T(1, 2, 'couettes', 'tshirt', '#f3a7bd', ['jupe', '#f3a7bd'], ['baskets', '#f3a7bd']), 1.25, -1.75, -3.2, PI); debout(T(4, 0, 'court', 'tshirt', '#ffffff', ['pantalon', '#2b2f3c'], nr), 1.35, -1.75, -4.5, PI);
    // where to put the feet: five pairs of soles
    N(5, i => { const a = [1.35, 1.35, 1, .8, .5][i], d = [.07, .2, .09, .17, .04][i]; rond(0, -2.1 - i * .78, .3, i % 2 ? '#f7d3e0' : '#fbe6ee'); DEUX(k => { const g = G.s(.1, .46, .05, 1.1); g.translate(0, 0, .07); g.rotateY(k * a + PI); met(g, '#c9497a', k * d * (1 - i * .05), .035, -2.1 - i * .78 + (i > 2 ? k * .1 : 0)); }); });
  },
  // the ground of a real hall: mats, a beam, a vaulting box, the lines of the court
  gym(o) {
    const { met, debout, bloc } = o; met(G.b(.06, .012, 6.4), '#ffffff', 0, .008, -4); met(G.t(.95, .03, 40), '#ffffff', 0, .0, -4, PI / 2);
    DEUX(k => N(3, i => { met(G.b(1.5, .09, 1.1), ['#3f78cf', '#e2543b', '#f0b429'][(i + (k > 0 ? 1 : 0)) % 3], k * 2.3, .045, -2.3 - i * 1.16); met(G.b(1.5, .012, .05), 'rgb(255,255,255)', k * 2.3, .092, -2.3 - i * 1.16); }));
    met(G.b(.14, .14, 3.1), '#d9a86c', -2.3, .62, -3.45); [-2.25, -4.65].forEach(z => { met(G.b(.08, .5, .08), ACIER, -2.3, .33, z); met(G.b(.6, .05, .1), ACIER, -2.3, .11, z); }); bloc(-2.3, -3.45, .3, 1.6);
    N(4, i => met(G.b(.62 - i * .05, .2, 1.05 - i * .05), i % 2 ? '#c98f5a' : '#d9a86c', 2.3, .2 + i * .21, -3.6)); met(G.p(.2, .62), '#8a4a2c', 2.3, 1.02, -3.6, PI / 2); bloc(2.3, -3.6, .36, .6); met(G.b(.6, .03, .7), '#f6e0b8', 2.3, .22, -2.55, .22); bloc(2.3, -2.55, .3, .3);
    o.pose('sport', 0, 1.2, .0, -5.9); o.pose('sport', 4, -1.3, 0, -5.6); debout(T(2, 0, 'afro', 'tshirt', '#e2543b', ['short', '#33456e']), 1.3, 3.05, -4.75, -2.4);
  },
  // four tables, a clock on each; two people who have been thinking for a long time
  echecs(o) {
    const { met, table, chaise, assis } = o; [[-2.3, -2.6], [2.3, -2.6], [-2.3, -5.1], [2.3, -5.1]].forEach(([x, z], q) => { table(x, z, .9, .9, .74, BOIS, BOIS2); N(16, k => N(4, r => met(G.b(.085, .012, .085), (k + r + floor(k / 8)) % 2 ? '#f6e8cc' : '#6b4630', x - .3 + k % 8 * .086, .75, z - .3 + (r * 2 + floor(k / 8)) * .086))); N(12, k => { const c = k % 2 ? '#2b2126' : '#fffaf0', X = x - .3 + (k * 5 + q * 3) % 8 * .086, Z = k % 2 ? z - .3 + k % 3 * .086 : z + .3 - k % 3 * .086; met(G.c(.018, .03, .07, 10), c, X, .79, Z); met(G.s(.02), c, X, .84, Z); }); met(G.b(.07, .1, .2), q % 2 ? '#2f8f83' : '#c9405a', x + .41, .8, z); [-.05, .05].forEach(d => met(G.c(.038, .038, .012, 16), BLANC, x + .372, .81, z + d, 0, 0, PI / 2)); DEUX(k => chaise(x, z + k * .72, k > 0 ? PI : 0, '#6b4630')); });
    assis(T(0, 3, 'court', 'chemise', '#7f8fa8', ['pantalon', '#4a3a2e'], nr), 1.68, -2.3, -3.32 + .02, 0); assis(T(3, 0, 'couettes', 'pull', '#e98bab'), 1.25, -2.3, -1.88, PI); assis(T(4, 0, 'court', 'pull', '#f0b429'), 1.4, 2.3, -5.82, 0);
  },
  // glass cases, a rope, a bench before the statues
  musee(o) {
    const { s, met, bloc, debout, corde } = o; [[-2.35, -2.7], [2.35, -2.7], [-2.35, -4.7], [2.35, -4.7]].forEach(([x, z], i) => { met(G.b(1, .85, .8), '#fffaf0', x, .425, z); met(G.b(1.06, .06, .86), '#8a5a12', x, .88, z); verre(s, 1, .62, .8, x, 1.22, z, .18); DEUX(a => DEUX(b => met(G.b(.02, .62, .02), '#d9a441', x + a * .49, 1.22, z + b * .39))); met(G.b(1, .02, .8), '#d9a441', x, 1.54, z); bloc(x, z, .5, .4); });
    o.pose('musee', 0, -2.35, .91, -2.7, 1.15); o.pose('musee', 2, 2.35, .91, -4.7, 1.15); o.pose('musee', 1, 2.35, .91, -2.7, 1.1);
    // a necklace of clay beads, laid in a ring
    N(18, i => met(G.s(.032), ['#3f78cf', '#c8703f', '#2f8f83'][i % 3], -2.35 + cos(i * PI / 9) * .24, .95, -4.7 + sin(i * PI / 9) * .22)); met(G.s(.055, 1, 1, .5), '#d9a441', -2.35, .95, -4.45);
    met(G.b(1.5, .1, .45), '#7a2f24', 0, .46, -3.7); DEUX(k => met(G.b(.1, .42, .4), BOIS2, k * .62, .21, -3.7)); bloc(0, -3.7, .75, .24);
    corde([[-4, -9.15], [-2.2, -9.15], [2.6, -9.15], [4, -9.15]], false); debout(T(0, 2, 'long', 'impermeable', '#a8452a', jean, nr), 1.66, -3.3, -3.75, 1.2);
  },
  // to try oneself: the pendulum that draws in the sand, gears, the two mirrors
  decouvertes(o) {
    const { s, met, bloc, debout } = o, P = new THREE.Group(); met(G.c(1.05, 1.1, .3, 40), '#1f7fb5', 0, .15, -4.3); met(G.c(.95, .95, .02, 40), '#f0dcae', 0, .31, -4.3); N(6, i => { const a = i * PI / 6; met(G.b(1.5, .008, .02), '#c9a968', 0, .322, -4.3, 0, a); }); N(24, i => met(G.c(.018, .018, .12, 8), '#e2543b', cos(i * PI / 12) * .88, .38, -4.3 + sin(i * PI / 12) * .88));
    const fil = new THREE.Mesh(new THREE.CylinderGeometry(.008, .008, 3.95, 6), new THREE.MeshLambertMaterial({ color: NOIR })), boule = new THREE.Mesh(new THREE.SphereGeometry(.15, 26, 18), new THREE.MeshLambertMaterial({ color: '#d9a441' })), pointe = new THREE.Mesh(new THREE.ConeGeometry(.05, .14, 14), boule.material); fil.position.y = -1.97; boule.position.y = -4.02; pointe.position.y = -4.2; pointe.rotation.x = PI; P.add(fil, boule, pointe); P.position.set(0, 4.6, -4.3); s.add(P); bloc(0, -4.3, 1, 1);
    // gears on a table: 12 teeth drive 24
    o.table(-2.7, -2.7, 1.3, .9, .8, '#f0b429', '#8a6a1a'); [[-3, .2, 12, '#e2543b'], [-2.55, .3, 18, '#3f78cf']].forEach(([x, r, n, c]) => { met(G.c(r, r, .07, 30), c, x, .85, -2.7); met(G.c(.03, .03, .12, 10), ACIER, x, .88, -2.7); N(n, i => met(G.b(.06, .07, .045), c, x + cos(i * 2 * PI / n) * (r + .02), .85, -2.7 + sin(i * 2 * PI / n) * (r + .02), 0, -i * 2 * PI / n)); });
    // a prism: white light goes in, the rainbow comes out
    o.table(2.7, -2.7, 1.3, .9, .8, '#f0b429', '#8a6a1a'); met(G.c(.14, .14, .2, 3), '#cfeaf5', 2.65, .9, -2.7); met(G.b(.5, .012, .02), '#ffffff', 2.3, .9, -2.7); N(6, i => met(G.b(.5, .01, .035), ['#e2402f', '#f28a3c', '#f6d23c', '#4fae5a', '#3f78cf', '#7a4fc0'][i], 3, .9, -2.82 + i * .045, 0, (2.5 - i) * -.09));
    debout(T(1, 1, 'boucles', 'tshirt', '#2f8f83'), 1.3, 1.25, -3.2, -2.3); debout(T(4, 0, 'couettes', 'tshirt', '#f0b429'), 1.2, -2.6, -5.1, 1.2);
    let t = 0; return dt => { t += dt; const a = .2 * sin(t * 2 * PI / 4.02), d = t * .02; P.rotation.set(a * cos(d), 0, a * sin(d)); };      // a wire of 4 m: one swing there and back takes 4 s
  },
  // two benches with stools, a microscope, glassware, goggles
  labo(o) {
    const { met, table, tabouret, assis, bloc } = o; DEUX(k => { const x = k * 2.25, z = -3.7; met(G.b(1.15, .06, 3), '#fbfdfd', x, .92, z); met(G.b(.95, .86, 2.8), k > 0 ? '#9fd0cb' : '#8fc7c2', x, .45, z); N(3, i => met(G.b(.02, .6, .84), '#e4f3f1', x - k * .49, .5, z - .93 + i * .93)); bloc(x, z, .58, 1.5); [-1, 0, 1].forEach(i => tabouret(x - k * .0 + k * .95, z + i * .95, '#1f8178')); });
    // the microscope
    const X = -2.3, Z = -2.8; met(G.b(.24, .04, .3), NOIR, X, .97, Z); met(G.b(.07, .36, .08), BLANC, X, 1.15, Z - .1); met(G.b(.2, .025, .2), NOIR, X, 1.1, Z + .03); met(G.c(.04, .035, .26, 14), BLANC, X, 1.35, Z + .02, .35); met(G.c(.028, .028, .08, 12), NOIR, X, 1.5, Z + .08, .35); met(G.c(.02, .025, .09, 12), ACIER, X, 1.17, Z + .03);
    o.pose('labo', 1, -2.3, .95, -3.7); o.pose('labo', 2, -2.35, .95, -4.7); o.pose('labo', 4, 2.2, .95, -4.6); o.pose('labo', 5, 2.3, .95, -3.5);
    // a rack of six tubes, goggles
    met(G.b(.5, .05, .14), BOIS, 2.25, 1.1, -2.7); met(G.b(.5, .03, .14), BOIS, 2.25, .96, -2.7); N(6, i => { met(G.c(.02, .02, .24, 10), '#e6f4f6', 2.05 + i * .08, 1.09, -2.7); met(G.c(.018, .018, .12, 10), VIF[i], 2.05 + i * .08, 1.03, -2.7); }); [-.06, .06].forEach(d => met(G.t(.05, .012, 16), '#e2543b', -2 + d, 1, -3.25, -PI / 2.4));
    assis({ ...T(2, 0, 'long', 'chemise', '#ffffff'), }, 1.55, -3.2, -2.75, PI / 2, .2);
  },
  // reading tables and their green lamps, two double shelves, poufs for the smallest
  biblio(o) {
    const { met, table, chaise, assis, bloc, rond } = o; DEUX(k => { const x = k * 2.45, z = -2.35; met(G.b(1.9, 1.35, .1), BOIS2, x, .68, z); [0, 1, 2].forEach(r => { met(G.b(1.9, .04, .5), BOIS, x, .08 + r * .44, z); DEUX(q => { let X = x - .88; for (let i = 0; X < x + .84; i++) { const w = .045 + (i * 7 + r * 3) % 4 * .014, h = .27 + (i * 5 + r) % 4 * .03; if (i % 9 !== 7) met(G.b(w, h, .17), VIF[(i * 3 + r + (q > 0 ? 2 : 0)) % 8], X + w / 2, .1 + r * .44 + h / 2, z + q * .15); X += w + .006; } }); }); met(G.b(1.9, .04, .5), BOIS, x, 1.36, z); DEUX(q => met(G.b(.04, 1.36, .5), BOIS2, x + q * .95, .68, z)); bloc(x, z, .97, .27); });
    table(-2.35, -5, 1.9, .95, .74, BOIS, BOIS2); DEUX(k => { const x = -2.35 + k * .5; met(G.c(.09, .1, .02, 18), '#d9a441', x, .75, -5); met(G.c(.012, .012, .3, 8), '#d9a441', x, .9, -5); met(G.p(.055, .2), '#2f8f5a', x, 1.07, -5, 0, 0, PI / 2); DEUX(q => { chaise(x, -5 + q * .74, q > 0 ? PI : 0, '#3f5f9f'); if (q * k > 0) { met(G.b(.17, .02, .24), '#fffdf6', x - .09, .755, -5 + q * .28, 0, 0, .06); met(G.b(.17, .02, .24), '#fffdf6', x + .09, .755, -5 + q * .28, 0, 0, -.06); } }); }); assis(T(1, 4, 'long', 'pull', '#7a5cc4'), 1.5, -1.85, -4.26, PI); assis(T(3, 0, 'court', 'pull', '#f28a3c'), 1.35, -2.85, -5.74, 0);
    rond(2.4, -4.9, 1.3, '#f0b429'); rond(2.4, -4.9, 1.12, '#fbe7b4', .028); [[1.75, -4.5, '#e2543b'], [3, -4.45, '#3f78cf'], [2.5, -5.55, '#58a65c']].forEach(([x, z, c]) => { met(G.s(.34, 1, .62, 1), c, x, .2, z); bloc(x, z, .28, .28); }); assis(T(4, 0, 'couettes', 'tshirt', '#f6d23c'), 1.1, 2.5, -5.5, 0, -.1); met(G.b(.3, .02, .2), '#fffdf6', 2.5, .5, -5.16, .4);
  },
  // the queue between its ropes, a table to fill in papers, the machine in its corner
  banque(o) {
    const { met, corde, debout, table, bloc, tr } = o; corde([[-2.9, -2.2], [-1, -2.2], [-1, -4]], true); corde([[-3.3, -3.3], [-2.05, -3.3], [-2.05, -5.2]], true); debout(T(0, 1, 'court', 'impermeable', '#7f8fa8', ['pantalon', '#4a3a2e'], nr), 1.74, -1.52, -3.9, PI); debout(T(2, 0, 'long', 'pull', '#c9405a'), 1.62, -1.55, -2.85, PI);
    table(2.4, -2.7, 1.6, .75, 1.02, '#d9c7a0', '#2f6b4f'); [-.5, .05].forEach(d => { met(G.b(.21, .008, .29), '#fffdf6', 2.4 + d, 1.025, -2.65, 0, d); met(G.c(.008, .008, .16, 6), '#3f78cf', 2.58 + d, 1.035, -2.65, PI / 2, .6); }); met(G.c(.05, .05, .12, 14), '#2f6b4f', 2.98, 1.08, -2.8);
    // the cash machine: screen, keys hidden under a hood, the slot
    met(G.b(.8, 1.55, .6), '#2f6b4f', 2.75, .78, -5); met(G.b(.56, .4, .04), '#bfe6f5', 2.75, 1.2, -4.69, -.12); met(G.b(.5, .1, .22), '#1f4a37', 2.75, .93, -4.6); N(9, i => met(G.b(.07, .03, .045), BLANC, 2.66 + i % 3 * .09, .8, -4.62 + floor(i / 3) * .055)); met(G.b(.3, .03, .03), NOIR, 2.75, .62, -4.69); met(G.b(.24, .012, .14), '#9fd0a8', 2.75, .62, -4.63); bloc(2.75, -4.95, .45, .42);
    affiche(o.s, .9, .5, 2.75, 1.85, -4.72, 0, (g, w, h) => { g.fillStyle = '#2f6b4f'; g.fillRect(0, 0, w, h); g.textAlign = 'center'; g.textBaseline = 'middle'; ecrit(g, tr('Cache ton code'), w / 2, h / 2 + 4, 64, '#fffaf0', w - 50); });
  },
  // ticket machines, gates, a bench, the strip that feet and white canes can feel
  station(o) {
    const { met, bloc, debout, assis, banc, tr } = o; DEUX(k => { const x = k * 2.9, z = -2.2; met(G.b(.75, 1.5, .5), '#17458f', x, .75, z); met(G.b(.52, .38, .04), '#bfe6f5', x, 1.2, z + .25); met(G.b(.2, .05, .04), '#f0b429', x + .18, .86, z + .26); met(G.b(.3, .14, .05), NOIR, x, .5, z + .25); bloc(x, z, .4, .3); });
    // three gates side by side; the wide one, in the middle, for a pram or a wheelchair
    [-2.35, -1.0, 1.0, 2.35].forEach((x, i) => { met(G.b(.24, .95, 1.3), '#dfe5ea', x, .48, -4.2); met(G.b(.26, .05, 1.34), '#17458f', x, .97, -4.2); met(G.c(.05, .05, .012, 18), i === 3 ? '#e2402f' : '#3aa65a', x, 1, -3.72); bloc(x, -4.2, .13, .66); }); [-1.95, -1.4, 1.4, 1.95].forEach(x => met(G.b(.28, .5, .03), '#9fd0ee', x, .62, -4.2));
    banc(-2.7, -6, 1.5, 0, '#17458f'); assis(T(4, 0, 'boucles', 'pull', '#f0b429'), 1.62, -2.95, -6, 0); met(G.b(.5, .34, .2), '#c9405a', -2.15, .18, -5.55); met(G.b(.16, .05, .03), NOIR, -2.15, .38, -5.55);
    met(G.b(9.4, .016, .42), '#f6c940', 0, .01, -8.95); N(44, i => [-.11, .0, .11].forEach(d => met(G.s(.03, 1, .5, 1), '#e0ae1e', -4.55 + i * .212, .022, -8.95 + d))); debout(T(1, 3, 'court', 'chemise', '#3f78cf', ['pantalon', '#2b2f3c'], nr), 1.75, 3, -5.9, -2.2);
    affiche(o.s, 1.7, .5, 0, 2.55, -4.2, 0, (g, w, h) => { g.fillStyle = '#17458f'; g.fillRect(0, 0, w, h); g.textAlign = 'center'; g.textBaseline = 'middle'; ecrit(g, tr('Vers les quais'), w / 2, h / 2 + 4, 78, '#fffaf0', w - 60); }); met(G.b(1.8, .6, .06), NOIR, 0, 2.55, -4.24); DEUX(k => met(G.c(.012, .012, 1.7, 6), NOIR, k * .7, 3.7, -4.24));
  },
  // the scales, parcels on a trolley, a table with a pen on a chain, the yellow box with two slots
  poste(o) {
    const { met, bloc, debout, table, corde, tr } = o, colis = (x, y, z, w, h, d, a = 0) => { met(G.b(w, h, d), '#c9955c', x, y + h / 2, z, 0, a); met(G.b(.05, h + .006, d + .006), '#f0dcae', x, y + h / 2, z, 0, a); };
    table(-2.5, -2.7, 1.5, .8, .95, '#f0c84a', '#8a6a1a'); met(G.b(.42, .06, .36), ACIER, -2.75, .99, -2.7); met(G.b(.38, .02, .32), '#e8eef0', -2.75, 1.03, -2.7); met(G.b(.24, .16, .04), NOIR, -2.75, 1.14, -2.95); met(G.b(.2, .1, .01), '#9ff0b0', -2.75, 1.15, -2.925); colis(-2.75, 1.04, -2.68, .3, .2, .22); N(3, i => met(G.b(.22, .008, .15), ['#fffdf6', '#fbe6ee', '#dff0fb'][i], -2.05, .96 + i * .009, -2.65, 0, i * .25));
    // the trolley
    const X = 2.6, Z = -2.7; met(G.b(1.4, .06, .8), '#17458f', X, .26, Z); DEUX(a => DEUX(b => met(G.c(.1, .1, .06, 18), NOIR, X + a * .55, .1, Z + b * .3, 0, 0, PI / 2))); met(G.b(.04, .8, .7), '#17458f', X + .7, .66, Z); colis(X - .35, .29, Z, .5, .4, .5); colis(X + .25, .29, Z + .05, .55, .3, .45, .1); colis(X - .3, .69, Z, .36, .25, .35, .3); colis(X + .22, .59, Z, .3, .35, .3, -.2); bloc(X, Z, .75, .42);
    // the box
    met(G.b(1, 1.15, .5), '#f6c526', 2.7, .72, -5.2); met(G.b(.16, .2, .16), NOIR, 2.7, .08, -5.2); [-.25, .25].forEach(d => met(G.b(.36, .05, .03), NOIR, 2.7 + d, 1.02, -4.94)); bloc(2.7, -5.2, .52, .28); affiche(o.s, .9, .42, 2.7, .68, -4.94, 0, (g, w, h) => { g.fillStyle = '#17458f'; g.fillRect(0, 0, w, h); g.textAlign = 'center'; g.textBaseline = 'middle'; ecrit(g, tr('Ici'), w * .25, h / 2, 60, '#fffaf0', w * .4); ecrit(g, tr('Ailleurs'), w * .74, h / 2, 60, '#fffaf0', w * .42); g.fillStyle = '#fffaf0'; g.fillRect(w / 2 - 2, 20, 4, h - 40); });
    corde([[-3, -4.4], [-1.05, -4.4], [-1.05, -6]], true); debout(T(3, 0, 'couettes', 'tshirt', '#2f8f83'), 1.3, -1.7, -5.2, PI); met(G.b(.28, .2, .2), '#c9955c', -1.7, .86, -5.48); debout(T(0, 3, 'long', 'pull', '#3f78cf'), 1.64, 1.85, -4.5, 2.4);
  },
  // the waiting room: chairs along a low table of toys, scales, the height gauge, the folding screen
  docteur(o) {
    const { met, bloc, chaise, assis, table, tr } = o; [0, 1, 2, 3].forEach(i => chaise(-3.05, -1.95 - i * .72, PI / 2, i % 2 ? '#3f9a94' : '#f0b429')); assis(T(1, 1, 'long', 'pull', '#c9405a'), 1.64, -3.05, -2.67, PI / 2); assis(T(1, 2, 'boucles', 'tshirt', '#58a65c'), 1.05, -3.05, -3.39, PI / 2); met(G.b(.06, .06, .2), '#ffffff', -2.75, .72, -3.42);
    table(-1.75, -3.05, .8, 1.2, .4, '#ffe08a', '#d9a441'); [['#e2543b', 0], ['#3f78cf', .15], ['#58a65c', .3]].forEach(([c, d], i) => met(G.b(.13, .13, .13), c, -1.9 + (i % 2) * .14, .47, -3.3 + d, 0, i)); met(G.b(.13, .13, .13), '#f0b429', -1.86, .6, -3.2, 0, .5); N(5, i => met(G.t(.09 - i * .013, .022, 16), VIF[i], -1.6, .44 + i * .04, -2.75, PI / 2)); met(G.c(.014, .014, .26, 8), BOIS, -1.6, .53, -2.75);
    // scales and gauge: one stands on them before the doctor comes
    met(G.b(.5, .07, .5), BLANC, 2.7, .035, -2.5); met(G.b(.16, .015, .1), NOIR, 2.7, .075, -2.4); met(G.b(.2, 2, .05), BLANC, 2.7, 1.07, -2.78); N(19, i => met(G.b(i % 5 ? .07 : .14, .01, .006), i % 5 ? '#8d98a2' : '#e2543b', 2.7 - (i % 5 ? .06 : .03), .2 + i * .1, -2.752)); met(G.b(.24, .03, .26), '#3f9a94', 2.7, 1.5, -2.65); bloc(2.7, -2.62, .28, .28);
    N(4, i => { met(G.b(.72, 1.6, .04), i % 2 ? '#bfe3e0' : '#dff1ef', 2.05 + i * .62, .95, -5.05 + (i % 2 ? .1 : -.1), 0, i % 2 ? .32 : -.32); }); bloc(3, -5.05, 1.25, .28);
  },
  // seats that lean back, in a ring round the machine that makes the stars
  planetarium(o) {
    const { s, met, bloc, debout } = o, C = [0, -4.5], B = new THREE.Group(), noir = new THREE.MeshLambertMaterial({ color: '#4a4f66' }), m = new THREE.MeshBasicMaterial({ color: '#fff3c4' }), E = new THREE.Mesh(new THREE.SphereGeometry(.36, 30, 20), noir); B.add(E); N(46, i => { const y = 1 - 2 * (i + .5) / 46, r = Math.sqrt(1 - y * y), a = i * 2.4, q = new THREE.Mesh(new THREE.SphereGeometry(.014 + i % 3 * .006, 6, 5), m); q.position.set(cos(a) * r * .36, y * .36, sin(a) * r * .36); B.add(q); }); B.position.set(C[0], 1.22, C[1]); s.add(B); met(G.c(.3, .42, .24, 30), '#1f2250', C[0], .12, C[1]); met(G.c(.07, .09, .75, 16), ACIER, C[0], .55, C[1]); met(G.t(.44, .025, 36), '#d9a441', C[0], 1.22, C[1], PI / 2); bloc(C[0], C[1], .42, .42);
    N(10, i => { const a = .42 + i * (2 * PI - .84) / 9 + PI / 2 - PI / 2, x = C[0] + sin(a) * 2.5, z = C[1] + cos(a) * 2.05, f = Math.atan2(C[0] - x, C[1] - z); if (abs(x) < .8) return; const q = (w, h, d, c, y, k, r = 0) => { const g = G.b(w, h, d); g.rotateX(r); g.translate(0, y, k); g.rotateY(f); met(g, c, x, 0, z); }; q(.56, .12, .6, '#5a62b8', .36, .02, -.12); q(.56, .9, .12, '#5a62b8', .72, -.42, -.6); q(.34, .16, .1, '#8a93e0', 1.06, -.62, -.6); q(.12, .34, .12, NOIR, .17, 0); [-.32, .32].forEach(d => { const g = G.b(.07, .07, .5); g.translate(d, .55, -.02); g.rotateY(f); met(g, NOIR, x, 0, z); }); bloc(x, z, .34, .34); });
    return dt => { B.rotation.y += dt * .25; };
  },
  // the council table in a horseshoe, the see-through ballot box, the booth
  mairie(o) {
    const { s, met, bloc, chaise, assis, tr } = o, tab = (x, z, w, d) => { met(G.b(w, .06, d), BOIS, x, .75, z); met(G.b(w - .1, .68, d - .2), BOIS2, x, .36, z); bloc(x, z, w / 2, d / 2); }; tab(-2.1, -4.5, .7, 2.6); [-3.6, -4.5, -5.4].forEach((z, i) => { chaise(-2.8, z, PI / 2, '#a8452a'); met(G.b(.21, .008, .29), '#fffdf6', -2.1, .785, z, 0, .1); met(G.b(.02, .07, .2), BLANC, -1.9, .82, z); if (i !== 1) assis(i ? T(0, 3, 'court', 'chemise', '#33456e', ['pantalon', '#2b2f3c'], nr) : T(4, 0, 'afro', 'chemise', '#f0b429', ['pantalon', '#4a3a2e'], nr), 1.68, -2.8, z, PI / 2); });
    // the ballot box: everyone can see that it was empty this morning
    o.table(2.2, -3.2, 1.3, .75, .76, BOIS, BOIS2); verre(s, .5, .42, .36, 2.2, .98, -3.2, .3); met(G.b(.52, .04, .38), '#33456e', 2.2, 1.2, -3.2); met(G.b(.2, .012, .03), NOIR, 2.2, 1.222, -3.2); N(7, i => met(G.b(.15, .012, .1), i % 2 ? '#dfe9f4' : '#fffdf6', 2.08 + i % 3 * .11, .79 + i * .016, -3.24 + i % 2 * .08, 0, i)); met(G.b(.16, .012, .1), '#dfe9f4', 2.2, 1.27, -3.2, PI / 2 - .25);
    [0, 1].forEach(i => { const x = 2.1 + i * .95; met(G.b(.9, .04, .8), '#8a5c33', x, 2.1, -5.4); DEUX(k => met(G.b(.03, 2.1, .8), BOIS, x + k * .46, 1.05, -5.4)); N(9, k => met(G.c(.055, .06, 1.35, 8), i ? '#3f78cf' : '#a8452a', x - .4 + k * .1, 1.35, -5.02)); met(G.b(.86, .04, .35), BOIS2, x, 1, -5.6); }); bloc(2.58, -5.4, .97, .45); affiche(s, 1.7, .36, 2.58, 2.35, -5, 0, (g, w, h) => { g.fillStyle = '#fffaf0'; g.fillRect(0, 0, w, h); g.textAlign = 'center'; g.textBaseline = 'middle'; ecrit(g, tr('Ici, on vote en secret'), w / 2, h / 2 + 3, 54, '#8a3421', w - 40); });
  },
  // six desks for two, pencils, exercise books, schoolbags; three pupils who stayed
  ecole(o) {
    const { met, table, chaise, assis } = o; N(6, i => { const x = (i % 2 ? 1 : -1) * 2.15, z = -2.2 - floor(i / 2) * 1.6; table(x, z - .55, 1.5, .6, .68, '#e8c48c', '#3f5f9f'); met(G.b(1.5, .02, .05), BOIS2, x, .7, z - .82); DEUX(k => { const X = x + k * .38; chaise(X, z, PI, ['#e2543b', '#3f78cf', '#58a65c'][floor(i / 2)]); met(G.b(.17, .012, .24), k > 0 ? '#9fc6e8' : '#f3b4c4', X - .05, .69, z - .5, 0, k * .12); met(G.c(.008, .008, .17, 6), '#f0b429', X + .16, .695, z - .5, PI / 2, .2); }); met(G.c(.045, .04, .11, 12), VIF[i], x, .74, z - .72); N(3, k => met(G.c(.007, .007, .17, 6), VIF[(i + k + 1) % 8], x - .015 + k * .015, .8, z - .72, k * .12 - .1)); if (i % 3 === 0) { const X = x - .95; met(G.b(.16, .34, .28), VIF[(i + 2) % 8], X + .1, .18, z + .1); } });
    assis(T(2, 0, 'couettes', 'tshirt', '#f0b429'), 1.2, -2.53, -3.8, PI); assis(T(0, 3, 'court', 'pull', '#3f78cf'), 1.25, 1.77, -2.2, PI); assis(T(4, 0, 'afro', 'tshirt', '#58a65c'), 1.2, 2.53, -5.4, PI);
  },
  // small round tables, each with the flag and the good morning of a language
  cafelangues(o) {
    const { s, met, guéridon, chaise, assis } = o, D = [[-2.5, -2.5, 'Buongiorno', ['#2f8f4e', '#ffffff', '#d6342c'], 1], [2.5, -2.5, 'Guten Tag', ['#22262c', '#d6342c', '#f6c526'], 0], [-2.5, -5, 'Moien', ['#e0343c', '#ffffff', '#4fb0e6'], 0], [2.5, -5, 'Bonjour', ['#26408f', '#ffffff', '#d6342c'], 1]];
    D.forEach(([x, z, mot, c, debout], i) => { guéridon(x, z, '#c43a33'); DEUX(k => { chaise(x + k * .78, z, -k * PI / 2, '#c43a33'); o.pose('cafe', i + (k > 0 ? 1 : 0), x + k * .22, .78, z + .05, .8); }); met(G.c(.01, .01, .5, 8), '#d9a441', x, 1.02, z - .12); c.forEach((q, r) => debout ? met(G.b(.1, .2, .012), q, x + .06 + r * .1, 1.17, z - .12) : met(G.b(.3, .067, .012), q, x + .16, 1.237 - r * .067, z - .12)); affiche(s, .95, .3, x, 1.62, z - .1, 0, (g, w, h) => { g.fillStyle = '#fffaf0'; g.fillRect(0, 0, w, h); g.textAlign = 'center'; g.textBaseline = 'middle'; ecrit(g, mot, w / 2, h / 2 + 4, 92, '#8f241e', w - 40); }); met(G.b(1, .35, .02), '#c43a33', x, 1.62, z - .115); met(G.c(.01, .01, .2, 6), '#d9a441', x, 1.36, z - .12); });
    assis(T(0, 3, 'long', 'pull', '#2f8f83'), 1.62, -3.28, -2.5, PI / 2); assis(T(4, 0, 'court', 'chemise', '#f0b429', jean, nr), 1.72, -1.72, -2.5, -PI / 2); assis(T(2, 0, 'frange', 'pull', '#7a5cc4'), 1.6, 3.28, -5, -PI / 2);
  },
  // rows of red seats that look at the stage, lights along the aisle
  theatre(o) {
    const { met, fauteuil, assis } = o; [-1.9, -3.1, -4.3, -5.5].forEach((z, r) => { DEUX(k => N(3, i => fauteuil(k * (1.35 + i * .72), z, PI, '#c22a45', '#d9a441'))); DEUX(k => { met(G.b(.06, .05, .12), '#ffe9a8', k * .95, .03, z); }); }); met(G.b(1.5, .014, 6.8), '#c22a45', 0, .008, -4); DEUX(k => met(G.b(.05, .016, 6.8), '#d9a441', k * .7, .009, -4));
    assis(T(1, 2, 'couettes', 'tshirt', '#f6d23c'), 1.2, -2.07, -4.3, PI); assis(T(3, 0, 'boucles', 'pull', '#3f78cf'), 1.64, -1.35, -4.3, PI); assis(T(0, 4, 'court', 'chemise', '#fffaf0', jean, nr), 1.74, 2.07, -3.1, PI);
  },
  // wider seats, popcorn in the arm, small lights on the steps
  cinema(o) {
    const { met, fauteuil, assis } = o; [-2, -3.35, -4.7, -6.05].forEach((z, r) => { DEUX(k => N(3, i => { fauteuil(k * (1.35 + i * .78), z, PI, r % 2 ? '#3f6fd0' : '#5a4ab0', NOIR); if ((i + r) % 3 === 0) { const x = k * (1.35 + i * .78) + .36; met(G.c(.07, .05, .15, 16), '#e2543b', x, .72, z - .18); N(6, q => met(G.s(.028), '#fff3c4', x + cos(q) * .035, .81, z - .18 + sin(q) * .035)); } })); DEUX(k => N(2, q => met(G.b(.05, .02, .05), '#7fd0ff', k * .93, .012, z + q * .6))); });
    assis(T(2, 0, 'afro', 'tshirt', '#f28a3c'), 1.25, 1.35, -3.35, PI); assis(T(0, 3, 'long', 'pull', '#2f8f83'), 1.6, 2.13, -3.35, PI);
  },
  // one big table stained with paint, a potter's wheel, splashes on the floor
  atelier(o) {
    const { met, table, tabouret, assis, bloc, rond } = o; N(26, i => rond(-3.6 + (i * 1.71) % 7.2, -1.6 - (i * 2.37) % 5.4, .05 + i % 4 * .035, VIF[i % 8], .012 + i * .0004)); table(-2.2, -3.6, 1.5, 2.5, .76, '#e6d3b0', BOIS2); N(16, i => met(G.c(.03 + i % 3 * .03, .03 + i % 3 * .03, .006, 14), VIF[(i * 3) % 8], -2.8 + (i * .37) % 1.2, .766, -4.7 + (i * .83) % 2.2)); N(3, i => { const z = -4.4 + i * .85; met(G.b(.4, .01, .3), '#fffdf6', -2.5, .775, z, 0, .1 * i); met(G.c(.055, .045, .12, 14), '#dfe9ee', -2.1, .83, z - .2); N(3, q => { met(G.c(.007, .007, .24, 6), BOIS, -2.1 + q * .02 - .02, .97, z - .2, .12 * q - .1); met(G.c(.011, .004, .05, 8), VIF[i + q], -2.1 + q * .02 - .02, 1.1, z - .2 + .03 * q); }); tabouret(-3.15, z, '#b87400'); });
    met(G.s(.08, 1.4, .1, 1), '#e2543b', -2.55, .785, -4.35); met(G.s(.07, 1, .1, 1.3), '#3f78cf', -2.45, .785, -3.5); met(G.t(.07, .016, 16), '#f0b429', -2.5, .785, -2.7, PI / 2); assis(T(3, 0, 'couettes', 'tshirt', '#58a65c'), 1.15, -3.15, -3.55, PI / 2);
    // the wheel turns, the pot stays round
    const X = 2.5, Z = -3.2, V = new THREE.Group(), g = new THREE.Mesh(new THREE.LatheGeometry([[0, 0], [.1, 0], [.17, .1], [.18, .2], [.12, .3], [.14, .36]].map(a => new THREE.Vector2(...a)), 26), new THREE.MeshLambertMaterial({ color: '#b5714a', side: THREE.DoubleSide })), mq = new THREE.Mesh(new THREE.BoxGeometry(.02, .05, .02), g.material); mq.position.set(.19, .2, 0); V.add(g, mq); V.position.set(X, .68, Z); o.s.add(V); met(G.b(.8, .5, .7), '#dfe5ea', X, .27, Z); met(G.c(.36, .36, .08, 28), '#8d98a2', X, .58, Z); met(G.c(.24, .24, .05, 28), ACIER, X, .65, Z); bloc(X, Z, .42, .38); tabouret(X, Z + .78, '#b87400'); assis(T(0, 4, 'boucles', 'chemise', '#e8dcc6'), 1.6, X, Z + .74, PI, .02);
    [[2, -5.3], [3, -5.5]].forEach(([x, z], i) => { DEUX(k => met(G.b(.05, 1.6, .05), BOIS, x + k * .24, .78, z, -.1, 0, -k * .1)); met(G.b(.05, 1.5, .05), BOIS, x, .72, z - .3, .25); met(G.b(.66, .5, .03), '#fffdf6', x, 1.15, z + .05, -.12); met(G.s(.14, 1, 1, .08), VIF[i * 2], x - .1, 1.18, z + .085); met(G.b(.3, .1, .01), VIF[i + 3], x + .08, 1.02, z + .1, -.12); bloc(x, z - .1, .36, .3); });
    return dt => { V.rotation.y += dt * 7; };
  },
  // behind the barriers: bricks, the mixer that turns, the wall one is building; helmets by the door
  chantier(o) {
    const { met, bloc, debout } = o, cone = (x, z) => { met(G.b(.34, .03, .34), '#f28a3c', x, .015, z); met(G.k(.14, .5, 18), '#f28a3c', x, .27, z); met(G.c(.07, .09, .09, 18), '#ffffff', x, .3, z); bloc(x, z, .12, .12); };
    [[-1.05, -2.2], [1.05, -2.2], [-1.05, -6.1], [1.05, -6.1]].forEach(q => cone(...q)); DEUX(k => { const x = k * 1.05; [1, .62].forEach((y, r) => N(8, i => met(G.b(.04, .14, .36), i % 2 ? '#ffffff' : '#e2402f', x, y, -2.85 - i * .36))); [-2.95, -5.2].forEach(z => { met(G.b(.05, 1.05, .05), ACIER, x, .52, z); met(G.b(.4, .04, .06), ACIER, x, .02, z); }); bloc(x, -4.1, .1, 1.45); });
    // the wall: one brick lies across two, so the joints never meet
    N(5, r => N(r % 2 ? 6 : 5, i => { const fin = r % 2 && (i === 0 || i === 5), w = fin ? .17 : .36, x = -3.55 + (r % 2 ? (i ? (i === 5 ? 1.8 : i * .38 - .0) : 0) : i * .38 + .19) - (fin && i ? 0 : 0); if (r === 4 && i > 2) return; met(G.b(w, .16, .22), ['#c8603f', '#b8553a', '#d06c4a'][(i + r) % 3], x, .09 + r * .18, -3.1); })); met(G.b(2, .92, .16), '#cfc8ba', -2.65, .0, -3.1); bloc(-2.65, -3.1, 1.05, .16); met(G.b(.24, .012, .12), ACIER, -2.1, .83, -3.1); met(G.c(.02, .02, .12, 8), BOIS, -1.95, .86, -3.1, 0, 0, PI / 2);
    met(G.b(1, .1, .8), BOIS, -2.7, .05, -5); N(18, i => met(G.b(.3, .12, .2), i % 2 ? '#c8603f' : '#b8553a', -3 + i % 3 * .31, .17 + floor(i / 6) * .13, -5.15 + floor(i % 6 / 3) * .24)); bloc(-2.7, -5, .5, .42);
    // the mixer
    const M = new THREE.Group(), or = new THREE.MeshLambertMaterial({ color: '#f0a81e', side: THREE.DoubleSide }), cu = new THREE.Mesh(new THREE.LatheGeometry([[0, -.42], [.2, -.42], [.4, -.1], [.38, .12], [.22, .42]].map(a => new THREE.Vector2(...a)), 26), or), pal = new THREE.Mesh(new THREE.BoxGeometry(.84, .05, .05), new THREE.MeshLambertMaterial({ color: '#8a5f10' })); M.add(cu, pal); const X = 2.6, Z = -3; M.position.set(X, .98, Z); M.rotation.set(.75, 0, 0); o.s.add(M); DEUX(k => { met(G.b(.07, 1, .07), NOIR, X + k * .5, .5, Z, 0, 0, 0); met(G.b(.07, .07, .9), NOIR, X + k * .5, .05, Z); met(G.c(.05, .05, .1, 12), ACIER, X + k * .46, .98, Z, 0, 0, PI / 2); }); met(G.b(1, .07, .07), NOIR, X, .18, Z - .35); bloc(X, Z, .6, .5);
    // the wheelbarrow
    met(G.b(.6, .3, .8), '#2f8f5a', X, .5, -4.9); met(G.b(.5, .03, .7), '#cfc0a0', X, .65, -4.9); met(G.c(.18, .18, .08, 22), NOIR, X, .18, -5.5, 0, 0, PI / 2); DEUX(k => { met(G.c(.02, .02, 1.5, 8), ACIER, X + k * .25, .42, -4.75, PI / 2 - .12); met(G.b(.04, .36, .04), ACIER, X + k * .25, .18, -4.6); }); bloc(X, -4.95, .36, .75);
    debout({ ...T(3, 0, 'court', 'tshirt', '#f6d23c', jean, ['bottes', '#8a5c33']), tete: ['casque', '#f0b429'] }, 1.74, 2.75, -2.15, PI); return dt => { cu.rotation.y += dt * 1.6; pal.rotation.y += dt * 1.6; };
  },
  // the pole, boots standing ready inside the trousers, coats and helmets on their hooks, hoses rolled up
  caserne(o) {
    const { met, bloc, debout, rond, tr } = o; rond(0, -4, .8, '#e2402f'); rond(0, -4, .62, '#ffffff', .026); met(G.c(.05, .05, 4.6, 18), '#e6c04a', 0, 2.3, -4); met(G.t(.72, .05, 32), '#e2402f', 0, 4.55, -4, PI / 2); met(G.c(.68, .68, .02, 32), '#33384a', 0, 4.585, -4); bloc(0, -4, .1, .1);
    DEUX(k => { const x = k * 2.5; met(G.b(.5, .06, 3.2), BOIS, x, .42, -3.6); [-2.2, -5].forEach(z => met(G.b(.44, .4, .06), BOIS2, x, .2, z)); DEUX(q => met(G.b(.05, 2, .05), NOIR, x, 1, -3.6 + q * 1.6)); met(G.b(.05, .05, 3.2), NOIR, x, 1.95, -3.6); bloc(x, -3.6, .28, 1.65);
      N(4, i => { const z = -2.45 - i * .78; met(G.c(.16, .2, .72, 12), '#1f2a44', x, 1.35, z); met(G.t(.185, .018, 18), '#dff03c', x, 1.18, z, PI / 2); met(G.t(.172, .018, 18), '#dff03c', x, 1.42, z, PI / 2); DEUX(q => met(G.p(.05, .46), '#1f2a44', x, 1.36, z + q * .2, q * .1)); met(G.s(.15, 1, .78, 1.05), '#e8d23a', x, 2.08, z); met(G.b(.3, .025, .34), '#e8d23a', x + k * -.03, 2.03, z); met(G.b(.02, .08, .18), ACIER, x - k * .15, 2.1, z);
        // trousers rolled down on the boots: one jumps in, both legs at once
        DEUX(q => { met(G.c(.065, .07, .26, 14), NOIR, x - k * .52, .13, z + q * .1); met(G.b(.2, .08, .12), NOIR, x - k * .57, .04, z + q * .1); met(G.c(.1, .09, .16, 14), '#1f2a44', x - k * .52, .3, z + q * .1); met(G.t(.095, .02, 14), '#dff03c', x - k * .52, .25, z + q * .1, PI / 2); }); }); bloc(x - k * .5, -3.6, .22, 1.5); });
    [[-2.4, -6.1], [2.9, -6.1]].forEach(([x, z]) => { N(4, i => met(G.t(.09 + i * .075, .035, 30), '#e6d9b8', x, .05, z, PI / 2)); met(G.c(.04, .05, .2, 12), '#d9a441', x + .36, .05, z + .1, 0, 0, PI / 2); bloc(x, z, .36, .36); });
  },
  // stalls in two rows under striped awnings, crates of what the season gives, a pair of scales
  marche(o) {
    const { met, bloc, debout } = o; DEUX(k => [-2.6, -5].forEach((z, r) => { const x = k * 2.35, c = ['#e2543b', '#3f8a5a', '#f0b429', '#3f78cf'][r * 2 + (k > 0 ? 1 : 0)]; met(G.b(1.5, .08, 1.7), BOIS, x, .78, z, 0, 0, k * -.0); met(G.b(1.4, .7, 1.6), '#fff6e4', x, .37, z); N(5, i => met(G.b(.02, .5, .16), c, x - k * .71, .46, z - .66 + i * .33)); N(4, i => { const X = x - .36 + i % 2 * .72, Z = z - .42 + floor(i / 2) * .84, t = [['#e2402f', .075], ['#f6a81e', .085], ['#7fb04a', .07], ['#8a3f7a', .06], ['#d9c23c', .07], ['#f07a2e', .05]][(i + r * 2 + (k > 0 ? 3 : 0)) % 6]; met(G.b(.64, .16, .74), '#c99a62', X, .88, Z); met(G.b(.58, .02, .68), '#8a5c33', X, .965, Z); N(20, q => { met(G.s(t[1]), t[0], X - .22 + q % 4 * .147, .99 + (q % 3) * .02, Z - .27 + floor(q / 4) * .135); }); met(G.b(.16, .11, .012), BLANC, X, 1.13, Z + .33); met(G.b(.1, .02, .004), NOIR, X, 1.13, Z + .338); });
      DEUX(a => DEUX(b => met(G.b(.05, 2.35, .05), BOIS2, x + a * .72, 1.17, z + b * .84))); N(6, i => met(G.b(1.85, .03, .31), i % 2 ? '#fffaf0' : c, x, 2.42, z - .775 + i * .31, 0, 0, k * .16)); bloc(x, z, .78, .88); }));
    // the old scales: two pans, equal when the beam lies flat
    const X = 2.35, Z = -3.78; met(G.c(.14, .16, .05, 18), '#d9a441', X, .88 - .06, Z + .36); o.table(X, Z, .5, .5, .8, BOIS, BOIS2); met(G.c(.02, .03, .42, 10), '#d9a441', X, 1.02, Z); met(G.b(.56, .025, .03), '#d9a441', X, 1.23, Z); DEUX(k => { met(G.c(.006, .006, .22, 5), ACIER, X + k * .26, 1.12, Z); met(G.c(.13, .07, .03, 20), '#d9a441', X + k * .26, 1.01, Z); met(G.s(.05), k > 0 ? '#e2402f' : '#8d98a2', X + k * .26, 1.06, Z); });
    debout(T(1, 1, 'long', 'impermeable', '#2f8f83', jean, nr), 1.64, -1.15, -3.8, -PI / 2); debout(T(4, 0, 'boucles', 'tshirt', '#f0b429'), 1.2, 1.2, -2.3, PI / 2); met(G.c(.15, .11, .2, 16), '#c99a62', -1.35, .56, -3.45); met(G.t(.13, .014, 18), '#8a5c33', -1.35, .68, -3.45);
  },
  // deck chairs, towels, the children's pool with its low edge, the shower before the water
  piscine(o) {
    const { s, met, bloc, debout, tr } = o, chaise = (x, z, c) => { met(G.b(.62, .05, 1.2), c, x, .34, z); met(G.b(.62, .7, .05), c, x, .62, z + .78, .6); DEUX(a => { met(G.b(.05, .05, 1.3), BLANC, x + a * .33, .32, z); [-.5, .5].forEach(d => met(G.b(.05, .32, .05), BLANC, x + a * .33, .16, z + d)); }); N(4, i => met(G.b(.63, .052, .1), '#ffffff', x, .341, z - .5 + i * .3)); bloc(x, z + .15, .36, .8); };
    chaise(-3, -2.4, '#e2543b'); chaise(-2, -2.4, '#3f78cf'); met(G.b(.34, .06, .5), '#f0b429', -3, .4, -2.6, 0, .2);
    // the small pool: 30 cm of water
    const X = -2.45, Z = -5.05; met(G.t(1.02, .15, 44), '#f6c526', X, .15, Z, PI / 2); met(G.t(1.02, .1, 44), '#ffffff', X, .3, Z, PI / 2); const eau = new THREE.Mesh(new THREE.CircleGeometry(1, 40), new THREE.MeshLambertMaterial({ color: '#5cc4e6', transparent: true, opacity: .8 })); eau.rotation.x = -PI / 2; eau.position.set(X, .22, Z); s.add(eau); o.pose('piscine', 1, X + .35, .2, Z + .3, .8); met(G.s(.1, 1.2, .8, .9), '#f6d23c', X - .4, .28, Z); met(G.s(.06), '#f6d23c', X - .31, .39, Z); met(G.k(.025, .06, 8), '#f28a3c', X - .24, .385, Z, 0, 0, -PI / 2); bloc(X, Z, 1.02, 1.02);
    // the shower, its puddle, towels on hooks
    met(G.b(1.1, .05, 1.1), '#bfe6ee', 2.6, .025, -2.5); met(G.b(1.1, 2.3, .08), '#7fc4d6', 2.6, 1.15, -3.06); met(G.c(.022, .022, 1.2, 10), ACIER, 2.6, 1.6, -2.98); met(G.c(.022, .022, .36, 10), ACIER, 2.6, 2.2, -2.82, PI / 2); met(G.c(.05, .13, .06, 20), ACIER, 2.6, 2.16, -2.62); met(G.c(.07, .07, .05, 18), '#3f78cf', 2.6, 1.15, -3, PI / 2); bloc(2.6, -3.05, .56, .12); const pluie = new THREE.Group(), pm = new THREE.MeshBasicMaterial({ color: '#dff4fb', transparent: true, opacity: .7 }); N(16, i => { const g = new THREE.Mesh(new THREE.BoxGeometry(.008, .12, .008), pm); g.position.set(2.6 + cos(i * 2.4) * .1, (i / 16) * 2.1, -2.62 + sin(i * 2.4) * .1); pluie.add(g); }); s.add(pluie);
    met(G.b(1.7, .1, .06), BOIS, 2.6, 1.6, -5.2); DEUX(k => met(G.b(.07, 1.65, .07), BLANC, 2.6 + k * .84, .82, -5.2)); ['#f28a3c', '#e98bab', '#58a65c'].forEach((c, i) => { met(G.b(.42, .85, .05), c, 2.05 + i * .55, 1.15, -5.15); met(G.b(.425, .08, .055), '#ffffff', 2.05 + i * .55, .85, -5.15); }); bloc(2.6, -5.2, .9, .12); debout(T(2, 0, 'couettes', 'tshirt', '#3f78cf', ['short', '#e2543b']), 1.15, -1.02, -5.35, -PI / 2); debout(T(2, 1, 'court', 'tshirt', '#f0b429', ['short', '#33456e']), 1.72, -1, -4.65, -PI / 2 - .5);      // near the water, even 30 cm of it, a grown-up stays within reach of the child
    affiche(s, 1, .5, 2.6, 2.62, -3, 0, (g, w, h) => { g.fillStyle = '#1f93b5'; g.fillRect(0, 0, w, h); g.textAlign = 'center'; g.textBaseline = 'middle'; ecrit(g, tr('La douche d’abord'), w / 2, h / 2 + 4, 66, '#ffffff', w - 50); });
    return dt => { pluie.children.forEach(g => { g.position.y -= dt * 4; if (g.position.y < .05) g.position.y += 2.08; }); eau.position.y = .22 + .006 * sin(performance.now() / 500); };
  },
  // two desks with an adviser, suitcases, a compass rose on the floor
  voyages(o) {
    const { met, table, chaise, assis, debout, bloc, rond } = o; rond(0, -4, .88, '#1f8f6b'); rond(0, -4, .78, '#f6ecd4', .026); N(8, i => { const a = i * PI / 4, l = i % 2 ? .46 : .72; [0, 1].forEach(k => { const f = new THREE.Shape(); f.moveTo(0, l); f.lineTo(k ? .1 : -.1, .1); f.lineTo(0, 0); const g = new THREE.ShapeGeometry(f); if (k) g.index.array.reverse(); g.rotateX(-PI / 2); g.rotateY(-a); met(g, i === 0 ? (k ? '#b8281c' : '#e2543b') : k ? '#1d4f63' : '#3f8fa8', 0, .03 + i % 2 * -.001, -4); }); });
    DEUX(k => { const x = k * 2.4; table(x, -3, 1.5, .8, .76, '#f4ead2', '#1f8f6b'); met(G.b(.5, .32, .03), NOIR, x + k * .35, 1.05, -3.1, 0, k * -.4); met(G.b(.14, .14, .03), NOIR, x + k * .35, .84, -3.12); chaise(x, -3.75, 0, '#1f8f6b'); chaise(x, -2.25, PI, '#f0b429'); N(3, i => met(G.b(.16, .012, .24), VIF[i + (k > 0 ? 3 : 0)], x - k * .35, .77 + i * .012, -2.9, 0, i * .3)); }); assis(T(4, 0, 'long', 'chemise', '#1f8f6b', jean, nr), 1.64, -2.4, -3.75, 0); assis(T(1, 3, 'court', 'chemise', '#1f8f6b', jean, nr), 1.72, 2.4, -3.75, 0); assis(T(0, 2, 'frange', 'pull', '#e98bab'), 1.6, 2.4, -2.25, PI);
    [[-3, .4, .62, '#c9405a'], [-2.35, .34, .8, '#3f78cf'], [-1.75, .34, .5, '#f0b429']].forEach(([x, w, h, c], i) => { met(G.b(w + .1, h, .26), c, x, h / 2 + .06, -5.5); DEUX(k => { met(G.c(.05, .05, .04, 12), NOIR, x + k * .15, .05, -5.5, 0, 0, PI / 2); met(G.c(.01, .01, .3, 6), ACIER, x + k * .09, h + .18, -5.58); met(G.b(.02, h - .1, .012), '#ffffff', x + k * .1, h / 2 + .06, -5.365); }); met(G.b(.22, .025, .03), NOIR, x, h + .33, -5.58); met(G.c(.06, .06, .012, 16), VIF[(i * 2 + 3) % 8], x, h * .62, -5.365, PI / 2); }); bloc(-2.4, -5.5, .95, .18);
    // the signpost: how far it is, as the plane flies, from Paris
    affiche(o.s, 1, .24, 2.7, 2.66, -5.44, 0, (g, w, h) => { g.fillStyle = '#fffaf0'; g.fillRect(0, 0, w, h); g.textAlign = 'center'; g.textBaseline = 'middle'; ecrit(g, o.tr('Depuis Paris'), w / 2, h / 2 + 3, 72, '#1d2340', w - 40); });
    met(G.c(.045, .05, 2.5, 12), BOIS2, 2.7, 1.25, -5.5); met(G.c(.24, .28, .1, 20), BOIS, 2.7, .05, -5.5); bloc(2.7, -5.5, .25, .25); [['Tokyo 9 700 km', '#e2543b', .1], ['New York 5 800 km', '#3f78cf', -.12], ['Le Caire 3 200 km', '#f0b429', .06], ['Luxembourg 290 km', '#58a65c', -.06]].forEach(([t, c, r], i) => { met(G.b(1.36, .25, .03), c, 2.7, 2.3 - i * .32, -5.45, 0, r); affiche(o.s, 1.3, .2, 2.7, 2.3 - i * .32, -5.43, r, (g, w, h) => { g.fillStyle = c; g.fillRect(0, 0, w, h); g.textAlign = 'center'; g.textBaseline = 'middle'; ecrit(g, o.tr(t), w / 2, h / 2 + 3, 54, i === 2 ? '#3a2a08' : '#ffffff', w - 30); }); });
  }
};

export function milieu(genre, o) {
  const f = LIEU[genre]; if (!f) return null; const { s, met } = o, bloque = [], gens = [], bloc = (x, z, a, b) => bloque.push([x, z, a, b]), M = {
    ...o, G, bloc, pose(g, i, x, y, z, e = 1) { place(o.CHOSES[g](i), x, y, z, e).forEach(p => met(...p)); },
    rond(x, z, r, c, h = .02) { met(G.c(r, r, h, 36), c, x, h / 2, z); },
    table(x, z, w, d, h, c, pied) { met(G.b(w, .06, d), c, x, h - .03, z); DEUX(a => DEUX(b => met(G.b(.07, h - .06, .07), pied, x + a * (w / 2 - .08), (h - .06) / 2, z + b * (d / 2 - .08)))); bloc(x, z, w / 2, d / 2); },
    chaise(x, z, a, c) { const q = (g, k, X, Y, Z) => { g.translate(X, Y, Z); g.rotateY(a); met(g, k, x, 0, z); }; q(G.b(.42, .05, .42), c, 0, .46, 0); q(G.b(.42, .3, .04), c, 0, .8, -.2); DEUX(i => { q(G.c(.016, .016, .46, 8), NOIR, i * .18, .23, .18); q(G.c(.016, .016, .95, 8), NOIR, i * .18, .47, -.2); }); bloc(x, z, .2, .2); },
    tabouret(x, z, c) { met(G.c(.18, .18, .06, 20), c, x, .62, z); met(G.c(.03, .03, .6, 10), ACIER, x, .3, z); met(G.c(.18, .2, .03, 20), ACIER, x, .015, z); met(G.t(.14, .012, 18), ACIER, x, .22, z, PI / 2); bloc(x, z, .17, .17); },
    guéridon(x, z, c) { met(G.c(.42, .42, .04, 28), '#f4f0ea', x, .76, z); met(G.t(.42, .018, 28), c, x, .76, z, PI / 2); met(G.c(.035, .035, .74, 10), NOIR, x, .38, z); met(G.c(.05, .28, .05, 18), NOIR, x, .025, z); bloc(x, z, .42, .42); },
    fauteuil(x, z, a, c, bord) { const q = (w, h, d, k, X, Y, Z, r = 0) => { const g = G.b(w, h, d); g.rotateX(r); g.translate(X, Y, Z); g.rotateY(a); met(g, k, x, 0, z); }; q(.56, .14, .5, c, 0, .42, .02); q(.56, .68, .13, c, 0, .78, -.27, -.1); q(.58, .04, .14, bord, 0, 1.13, -.31, -.1); DEUX(i => { q(.07, .55, .5, NOIR, i * .33, .32, -.02); q(.09, .05, .46, bord, i * .33, .62, 0); }); q(.5, .32, .1, NOIR, 0, .18, -.2); bloc(x, z, .36, .32); },
    banc(x, z, w, a, c) { N(3, i => met(G.b(w, .05, .13), c, x, .46, z - .16 + i * .16)); N(2, i => met(G.b(w, .13, .04), c, x, .7 + i * .18, z - .3)); DEUX(k => { met(G.b(.06, .44, .42), NOIR, x + k * (w / 2 - .15), .22, z); met(G.b(.06, .9, .05), NOIR, x + k * (w / 2 - .15), .5, z - .33); }); bloc(x, z - .05, w / 2, .3); },
    // posts and the rope that hangs between them
    corde(l, barre = true) { l.forEach(([x, z], i) => { met(G.c(.16, .18, .04, 20), '#d9a441', x, .02, z); met(G.c(.025, .025, .95, 10), '#d9a441', x, .48, z); met(G.s(.05), '#d9a441', x, .98, z); bloc(x, z, .12, .12); if (!i) return; const [X, Z] = l[i - 1], n = 12, d = hypot(x - X, z - Z), a = Math.atan2(x - X, z - Z); for (let k = 0; k < n; k++) { const t = (k + .5) / n, g = G.c(.022, .022, d / n + .03, 8); g.rotateX(PI / 2); g.rotateX(-.45 * (t - .5) * -2 * -1); g.rotateY(a); met(g, '#b0283c', X + (x - X) * t, .9 - .2 * (1 - (2 * t - 1) ** 2), Z + (z - Z) * t); } if (barre) bloc((x + X) / 2, (z + Z) / 2, abs(x - X) / 2 + .03, abs(z - Z) / 2 + .03); }); },
    debout(t, h, x, z, a) { const p = enfant(t, h); p.objet.position.set(x, 0, z); p.objet.rotation.y = a; s.add(p.objet); gens.push(p); bloc(x, z, .24, .24); },
    assis(t, h, x, z, a, dy = 0) { const p = enfant(t, h); p.assis(true); p.objet.position.set(x, .12 + (1.65 - h) * .5 + dy, z); p.objet.rotation.y = a; s.add(p.objet); gens.push(p); }
  }, bouge = f(M);
  return { bloque, temps(dt) { gens.forEach((p, i) => p.temps(dt * (.8 + i * .1))); if (bouge) bouge(dt); } };
}
