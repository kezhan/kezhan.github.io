// L'aéroport, « Prends les commandes » : le vol, sans dessin. Un petit avion vu comme un point : portance, poids, poussée, traînée, et l'air qui bouge (le vent).
// Unités : mètres, secondes, radians. x vers l'est, z vers le sud, y vers le haut ; cap 0 = nord. La vitesse v est celle par rapport à l'AIR : c'est elle qui porte.
// Ordres de grandeur d'un petit avion à hélice : il décolle vers 100 km/h d'air, croise vers 190 km/h, et plane sur neuf à dix fois sa hauteur.
export const G = 9.81, VMIN = 28, CLMAX = 1.5, K = G / (VMIN * VMIN * CLMAX), CD0 = .045, KI = .06, PENTE0 = -.105, ALPHA_MAX = 13 * Math.PI / 180, DECROCHE = 15 * Math.PI / 180;
export const borne = (x, a, b) => Math.max(a, Math.min(b, x));
/** ce que porte l'aile selon son incidence : de plus en plus, puis d'un coup beaucoup moins */
export function cl(a) { const c = .35 + (CLMAX - .35) * a / ALPHA_MAX; return a <= ALPHA_MAX ? Math.max(-.5, c) : a <= DECROCHE ? CLMAX : Math.max(.7, CLMAX - (a - DECROCHE) * 9); }
export const incidence = c => (c - .35) * ALPHA_MAX / (CLMAX - .35);
export const cd = c => CD0 + KI * c * c;
/** ce que l'aile pourrait porter à cette vitesse, 1 = le poids de l'avion */
export const peutPorter = v => K * CLMAX * v * v / G;
export const neuf = o => Object.assign({ x: 0, y: 0, z: 0, cap: 0, v: 0, pente: 0, phi: 0, a: 0, sol: true, decroche: false, L: 0, D: 0, T: 0, roule: 0 }, o);
/** sol(x, z) : hauteur du terrain ; piste(x, z) : est-ce plat ici ? m : { gaz, sx, sy } ; o : { moteur, protege, seul (tire tout seul au bon moment) } */
export function pas(e, m, vent, dt, o, sol, piste) {
  const ux = Math.sin(e.cap), uz = -Math.cos(e.cap), face = -(vent.x * ux + vent.z * uz), gaz = o.moteur === false ? 0 : borne(m.gaz, 0, 1), T = 3.2 * gaz * Math.max(0, 1 - Math.max(0, e.v) / 90); e.T = T; let ev = '';
  if (e.sol) {                                             // on roule : l'air qui passe sur l'aile, c'est la vitesse au sol plus le vent de face
    let vs = e.v - face; const D = K * e.v * Math.abs(e.v) * cd(.45); e.D = Math.abs(D); const frein = gaz < .05 ? 3.4 : .12;
    vs += (T - D) * dt; vs = Math.max(0, vs - frein * dt); e.v = vs + face; e.roule += vs * dt; e.phi *= .8; e.pente = 0; e.cap += m.sx * .35 * Math.min(1, vs / 6) * dt; e.x += Math.sin(e.cap) * vs * dt; e.z -= Math.cos(e.cap) * vs * dt; e.y = sol(e.x, e.z); e.vs = vs;
    const tire = m.sy > .25 || o.seul && e.v > VMIN * 1.07; e.a = tire ? borne(e.a + .5 * dt, 0, .2) : e.a * .9; e.L = K * cl(e.a + .02) * e.v * Math.abs(e.v); e.peut = peutPorter(Math.max(0, e.v));
    if (tire && e.peut >= 1.12 && gaz > .1) { e.sol = false; e.pente = .02; e.a = .15; ev = 'envol'; } else if (!piste(e.x, e.z) && vs > 1) ev = 'bout';
    return ev;
  }
  const but = o.moteur === false && Math.abs(m.sy) < .08 ? PENTE0 : m.sy * .36;           // le manche choisit la pente ; moteur coupé, manche au milieu : le meilleur plané
  e.phi += (borne(m.sx, -1, 1) * .82 - e.phi) * Math.min(1, dt * 2.6);
  const q = K * e.v * e.v, veut = G * Math.cos(e.pente) / Math.cos(e.phi) + e.v * borne((but - e.pente) * 1.7, -.35, .35), max = o.protege ? ALPHA_MAX : .38; let a = borne(incidence(veut / q), -.12, max);
  if (!o.protege && m.sy > .3 && a > ALPHA_MAX) a = .38; e.a += (a - e.a) * Math.min(1, dt * (o.protege ? 8 : 5));
  const c = cl(e.a); e.L = q * c; e.D = q * (cd(c) + (e.a > DECROCHE ? .22 : 0)); e.peut = peutPorter(e.v);
  if (!e.decroche && e.a > DECROCHE + .02) { e.decroche = true; ev = 'decroche'; } else if (e.decroche && e.a < ALPHA_MAX && e.v > VMIN * 1.05) { e.decroche = false; ev = 'raccroche'; }
  e.v = Math.max(8, e.v + (T - e.D - G * Math.sin(e.pente)) * dt); e.pente = borne(e.pente + (e.L * Math.cos(e.phi) - G * Math.cos(e.pente)) / e.v * dt, -.9, .6); e.cap += e.L * Math.sin(e.phi) / (e.v * Math.cos(e.pente)) * dt;
  const h = e.v * Math.cos(e.pente), dx = Math.sin(e.cap) * h + vent.x, dz = -Math.cos(e.cap) * h + vent.z; e.vs = Math.hypot(dx, dz); e.x += dx * dt; e.z += dz * dt; e.vy = e.v * Math.sin(e.pente); e.y += e.vy * dt;
  const y = sol(e.x, e.z); if (e.y <= y) { if (!piste(e.x, e.z)) { ev = 'touche'; e.y = y; } else if (e.vy < -(o.doux || 4.6) || Math.abs(e.phi) > .45) { ev = 'rebond'; e.y = y + .3; e.pente = .07; e.v += 1.5; e.phi *= .3; } else { ev = 'pose'; e.chute = -e.vy; e.y = y; e.sol = true; e.pente = 0; e.roule = 0; e.decroche = false; const u = -(vent.x * Math.sin(e.cap) - vent.z * Math.cos(e.cap)); e.v = Math.hypot(dx, dz) + u; } }
  return ev;
}
