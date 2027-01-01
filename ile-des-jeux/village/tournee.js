/* The baker's round: the bread is baked, the van takes it to those who cannot come. One gets in, and each trip starts with a question and ends with something to understand.
 * The van and its driver's seat are those of the open city (jeu-ville/autos.js, jeu-ville/volant.js), imported, not copied. The stick drives as in the city: up goes, left and right steer, down brakes then backs.
 * The highway code holds by itself: the van stays on the roadway (never a pavement), stops for anyone in front, at the red light, behind the other car and at the level crossing.
 * A young child is driven by the baker; an older one drives, the baker only makes the U-turns and parks.
 *   const T = creer(m, { U, Son, age, foule, libre, change, paye, memoire }) ; T.monter() ; T.descendre() ; T.dedans() ; T.pres() ; T.ou() ; T.etat() */
import { voiture } from '../../jeu-ville/autos.js?v=1';
import { cockpit } from '../../jeu-ville/volant.js?v=1';
const { PI, sin, cos, atan2, hypot, min, max, abs } = Math, P = window.VILLAGE, CH = window.Chemin, angle = a => atan2(sin(a), cos(a)), borne = (x, a, b) => max(a, min(b, x));

/* ---------- the roads: their middle line, their width, how fast one may go ---------- */
const DEMI = .92;      // half the width of the van
const R = {}; for (const k in P.routes) { const r = P.routes[k], l = CH.courbe(r.pts), c = [0]; for (let i = 1; i < l.length; i++) c.push(c[i - 1] + hypot(l[i][0] - l[i - 1][0], l[i][1] - l[i - 1][1])); R[k] = { k, l, c, L: c[c.length - 1], lim: r.l / 2 - DEMI - .06, o: r.terre ? 0 : min(1.4, r.l / 2 - 1.3), vmax: r.terre ? 3.3 : k === 'grande' ? 8.3 : 5.5, terre: !!r.terre }; }
function point(r, s) { s = borne(s, 0, r.L - .001); let a = 0, b = r.c.length - 1; while (b - a > 1) { const m = (a + b) >> 1; if (r.c[m] <= s) a = m; else b = m; } const L = r.c[b] - r.c[a], k = (s - r.c[a]) / L, A = r.l[a], B = r.l[b]; return [A[0] + (B[0] - A[0]) * k, A[1] + (B[1] - A[1]) * k, (B[0] - A[0]) / L, (B[1] - A[1]) / L]; }
function pres(r, x, z) { let m = 1e9, o = null; for (let i = 0; i < r.l.length - 1; i++) { const a = r.l[i], b = r.l[i + 1], ux = b[0] - a[0], uz = b[1] - a[1], L2 = ux * ux + uz * uz, k = borne(((x - a[0]) * ux + (z - a[1]) * uz) / L2, 0, 1), px = a[0] + ux * k, pz = a[1] + uz * k, d = hypot(x - px, z - pz); if (d < m) { m = d; const L = Math.sqrt(L2); o = { r, d, s: r.c[i] + k * L, x: px, z: pz, tx: ux / L, tz: uz / L }; } } o.hors = o.d - r.lim; return o; }
function ou(x, z) { let m = null; for (const k in R) { const q = pres(R[k], x, z); if (!m || q.hors < m.hors) m = q; } return m; }
const J = {}; for (const k in R) if (k !== 'grande') J[k] = pres(R.grande, R[k].l[0][0], R[k].l[0][1]).s;      // where each street leaves the main street
/* The way from one place to another, on the right-hand side: [[x, z]…]. a and b: { k street, s metres along it, o (optional) how far to the right at that end } */
function trajet(a, b) {
  const pieces = []; if (a.k === b.k) pieces.push([R[a.k], a.s, b.s]); else { if (a.k !== 'grande') pieces.push([R[a.k], a.s, 0]); const s0 = a.k === 'grande' ? a.s : J[a.k], s1 = b.k === 'grande' ? b.s : J[b.k]; if (abs(s1 - s0) > 1) pieces.push([R.grande, s0, s1]); if (b.k !== 'grande') pieces.push([R[b.k], 0, b.s]); }
  const pts = [], dir = (r, s, g) => { const q = point(r, s); return [q[2] * g, q[3] * g]; };
  pieces.forEach(([r, s0, s1], n) => {
    const g = s1 >= s0 ? 1 : -1, L = abs(s1 - s0), premier = !n, dernier = n === pieces.length - 1, coupe = r.k === 'grande' ? 3.9 : 4.6;
    if (!premier) { const [q, t0, t1] = pieces[n - 1], d1 = dir(q, t1, t1 >= t0 ? 1 : -1), d2 = dir(r, s0, g), c = point(r, s0), croix = d1[0] * d2[1] - d1[1] * d2[0], k = abs(croix) < .3 ? .5 : croix > 0 ? .35 : 1;      // a right turn is taken wide, away from the corner of the pavement
      pts.push([c[0] + (-d1[1] * q.o - d2[1] * r.o) * k, c[1] + (d1[0] * q.o + d2[0] * r.o) * k]); }
    for (let u = premier ? 0 : coupe; u <= L - (dernier ? 0 : coupe) + .01; u += 1) { const q = point(r, s0 + g * u); let o = r.o; if (premier && a.o !== undefined) o = a.o + (r.o - a.o) * min(1, u / 6); if (dernier && b.o !== undefined) o = b.o + (o - b.o) * min(1, (L - u) / 6); pts.push([q[0] - q[3] * g * o, q[1] + q[2] * g * o]); }
    if (dernier) { const q = point(r, s1), o = b.o !== undefined ? b.o : r.o; pts.push([q[0] - q[3] * g * o, q[1] + q[2] * g * o]); }
  }); return pts;
}

export function creer(m, O) {
  const { U, Son } = O, jeune = O.age < 7, van = voiture('haute'); van.ferme = true; van.couleur('#f6efe0'); m.ajouter(van); const C = cockpit(van);
  const MAISON = { k: 'grande', s: pres(R.grande, 24.4, 0).s, o: 1.82 }, ARRETS = [
    { k: 'ecole', s: 22.4, o: 0, nom: 'l’école',
      q: jeune ? 'Le pain est cuit ! On le livre. Les enfants de l’école mangent à midi. Quand leur apporte-t-on le pain ?' : 'Le pain est cuit ! On le livre. À la cantine de l’école, il y a 4 tables, et 2 pains par table. Combien de pains charge-t-on ?',
      c: jeune ? ['Le matin', 'Le soir', 'La nuit'] : ['8 pains', '6 pains', '4 pains'], non: jeune ? 'À midi, le pain est déjà sur la table. Alors, quand part-il ?' : 'Compte de 2 en 2, une fois par table : 2, 4, 6…',
      oui: jeune ? 'Oui, le matin ! Le boulanger se lève très tôt.' : 'Oui : 4 fois 2, cela fait 8 pains.', la: 'Voilà l’école. Le pain est à la cantine : les enfants le mangeront à midi.' },
    { k: 'gare', s: R.gare.L - 3, o: 0, nom: 'la gare',
      q: 'Pour aller à la gare, on passe par le carrefour. Le feu est rouge : que fait la camionnette ?', c: ['Elle s’arrête et attend le vert', 'Elle passe très vite', 'Elle klaxonne et passe'], non: 'Au feu rouge, d’autres passent : des voitures, des piétons. Alors, que fait-on ?',
      oui: 'Oui ! Rouge, on s’arrête. Vert, on passe.', la: 'Voilà la gare. Ce pain part avec le train : ce soir, on le mangera dans une autre ville.' },
    { k: 'ferme', s: R.ferme.L - 2.6, o: 0, nom: 'la ferme',
      q: 'Le fermier a fait pousser le blé de ce pain. Sur le chemin de sa ferme, il y a des poules. Comment roule-t-on ?', c: ['Tout doucement', 'Très vite', 'En fermant les yeux'], non: 'Une poule peut traverser d’un seul coup. Alors, comment roule-t-on ?',
      oui: 'Oui, tout doucement : on a le temps de s’arrêter.', la: 'Voilà la ferme. Le fermier a donné son blé, il reçoit du pain. La boucle est bouclée !' },
    { k: 'grande', s: MAISON.s, o: MAISON.o, nom: 'la boulangerie',
      q: 'La camionnette est vide. Trois livraisons : qui a reçu son pain en premier ?', c: ['L’école', 'La gare', 'La ferme'], non: 'Souviens-toi : où mange-t-on à midi ?',
      oui: 'Oui : l’école, puis la gare, puis la ferme.', la: 'La tournée est finie ! Grâce à toi, tout le village a son pain.' }];
  const h = point(R.grande, MAISON.s), GARE = [h[0] + h[3] * MAISON.o, h[1] - h[2] * MAISON.o], E = { x: GARE[0], z: GARE[1], a: atan2(-h[2], -h[3]), v: 0, oeil: C.oeil, pas };      // parked along the pavement by the bakery, looking west
  let dedans = false, question = false, pilote = null, pivot = null, etape = 0, repondu = false, tache = '', note = '', tNote = 0, dits = {}, sortir = false, lacetV = 0, attendu = 0;
  try { const s = O.memoire && O.memoire.lire('tournee'); if (s && s.e >= 0 && s.e < ARRETS.length && isFinite(s.x)) { etape = s.e; E.x = s.x; E.z = s.z; E.a = s.a; } } catch (e) { /* nothing kept */ }
  const garder = () => { if (O.memoire) O.memoire.ecrire('tournee', { e: etape, x: E.x, z: E.z, a: E.a }); }, poser = () => { van.position.set(E.x, 0, E.z); van.rotation.y = E.a; }; poser(); m.garer([E.x, E.z, E.a]);
  const LIM = P.limites, dehors = (x, z) => max(LIM[0] + 4 - x, x - LIM[2] + 4, LIM[1] + 4 - z, z - LIM[3] + 4), CARREFOUR = P.carrefour, PN = [-73, 45.6];

  /* ---------- nobody is ever hit: how fast may the van go, with what stands in front? ---------- */
  function devant(x, z, loin, large) { const dx = x - E.x, dz = z - E.z, d = dx * sin(E.a) + dz * cos(E.a), l = abs(dx * cos(E.a) - dz * sin(E.a)); return d > .3 && d < loin && l < large ? d : -1; }
  function securite(ici, recule) {
    let v = 99, pourquoi = ''; const F = O.foule && O.foule(), moins = (lim, p) => { if (lim < v) { v = max(0, lim); pourquoi = p; } };
    if (F) for (let i = 0; i < 90; i++) { const g = F.ou(i); if (!g) break; if (!g.la) continue; if (recule) { const dx = g.x - E.x, dz = g.z - E.z, d = -(dx * sin(E.a) + dz * cos(E.a)); if (d > 0 && d < 5.5 && abs(dx * cos(E.a) - dz * sin(E.a)) < 1.8) return [0, 'gens']; continue; } const d = devant(g.x, g.z, 10, 1.75); if (d > 0) moins((d - 3.6) * 1.1, 'gens'); }
    if (recule) return [99, ''];
    const t = m.trafic(), da = devant(t.x, t.z, 11, 1.7); if (da > 0) moins((da - 5.4) * 1.1, 'auto');
    const vers = (p, a, b) => { const d = hypot(p[0] - E.x, p[1] - E.z); return d > a && d < b && (p[0] - E.x) * sin(E.a) + (p[1] - E.z) * cos(E.a) > d * .7 ? d : -1; };
    const dc = vers(CARREFOUR, 7.6, 17); if (dc > 0 && (ici.r.k === 'grande' ? t.phase !== 'v' : t.phase !== 'r')) moins((dc - 9.3) * 1.1, 'feu');      // the van stops before the zebra crossing, never on it
    const dt = vers(PN, 5, 14); if (dt > 0 && t.pn) moins((dt - 6.6) * 1.1, 'train');
    return [v, pourquoi];
  }
  const NOTES = { gens: 'Quelqu’un traverse : on s’arrête et on le laisse passer.', auto: 'Une voiture est devant nous : on garde ses distances.', feu: 'Le feu est rouge : on attend le vert.', vert: 'C’est vert : on y va !', train: 'Le train passe : on attend que la barrière se lève.', bord: 'On roule sur la route. Le trottoir est pour ceux qui marchent.', bout: 'Ici, on sort du village : ce sera pour une autre fois. Recule un peu.' };
  const auVert = raison => { if (note === 'feu' && !raison) { note = 'vert'; tNote = 1.6; U.bulle(NOTES.vert); } };      // the words change with the light, not after it
  function dire(k) { if (note === k) { tNote = 1.2; return; } if (dits[k] > 2 && (k === 'gens' || k === 'auto' || k === 'bord')) { tNote = 1.2; note = k; return; } dits[k] = (dits[k] || 0) + 1; note = k; tNote = 1.2; U.bulle(NOTES[k]); }

  /* ---------- the round ---------- */
  function proposer() {
    const A = ARRETS[etape]; if (repondu) return partir(); question = true; const l = A.c.map((t, i) => ({ t, i })); for (let i = l.length - 1; i; i--) { const j = Math.floor(Math.random() * (i + 1)); [l[i], l[j]] = [l[j], l[i]]; }
    const poser1 = t => U.bulle(t, l.map(x => ({ t: x.t, dire: x.t + '.', f: () => { if (x.i) { Son.bruit('non'); poser1(A.non); } else { Son.bruit('juste'); repondu = true; question = false; partir(A.oui + ' '); } } })), { question: true }); poser1(A.q);
  }
  function partir(avant = '') {
    const A = ARRETS[etape], ici = ou(E.x, E.z), cote = (E.x - ici.x) * -ici.tz + (E.z - ici.z) * ici.tx, pts = trajet({ k: ici.r.k, s: ici.s, o: abs(cote) < .5 ? 0 : hypot(E.x - GARE[0], E.z - GARE[1]) < 2.5 ? MAISON.o : undefined }, A), vise = pts[min(pts.length - 1, 4)];
    if (abs(angle(atan2(vise[0] - E.x, vise[1] - E.z) - E.a)) > 1.9) { pivot = { t: 0, a0: E.a }; }
    pilote = { pts, i: 0, fin: jeune }; m.baliser(pts); tache = jeune ? 'Le boulanger conduit jusqu’à ' + A.nom + '. Regarde bien la route !' : 'À toi de conduire jusqu’à ' + A.nom + ' : suis les cailloux dorés.'; note = ''; U.bulle(avant + tache); O.change();
  }
  function arriver() {
    const A = ARRETS[etape]; E.v = 0; pilote = null; m.baliser(null); Son.bruit('juste'); repondu = false; const fini = etape === ARRETS.length - 1; etape = fini ? 0 : etape + 1; garder(); question = true; if (fini) O.paye();
    U.bulle(A.la, fini ? [{ t: 'Descendre', f: descendre }, { t: 'Refaire la tournée', f: proposer }] : [{ t: 'On continue !', f: proposer }], { question: true }); O.change();
  }
  function monter() { if (dedans || !O.libre()) return; dedans = true; sortir = false; E.v = 0; note = ''; m.garer(null); m.conduire(E); Son.bruit('porte'); O.change(); proposer(); }
  function descendre() {
    if (!dedans) return; if (abs(E.v) > .3) { sortir = true; return; } sortir = false; dedans = question = false; pilote = pivot = null; m.baliser(null); C.montre(false); m.conduire(null);
    let p = null; for (const d of [1.9, -1.9, 2.6, -2.6]) { const x = E.x - cos(E.a) * d, z = E.z + sin(E.a) * d; if ([1, 2, 4].includes(m.carte.sorte(x, z))) { p = [x, z]; break; } } p = p || m.carte.proche(E.x - cos(E.a) * 1.9, E.z + sin(E.a) * 1.9) || [E.x, E.z];      // one gets out on the pavement side
    m.placer(p[0], p[1], E.a); m.garer([E.x, E.z, E.a]); garder(); Son.bruit('porte'); O.change(); O.dehors();
  }

  /* ---------- one step of the van ---------- */
  function pas(dt, ax, az) {
    C.montre(m.perso() === 2 && m.mode() === 'rue'); const a0 = E.a;
    if (pivot) { pivot.t += dt / 3; const k = min(1, pivot.t), e = k * k * (3 - 2 * k); E.a = pivot.a0 + PI * e; if (k >= 1) { E.a = angle(E.a); pivot = null; } E.v = 0; }
    else {
      const ici = ou(E.x, E.z); let vmax = ici.r.vmax, gaz = 0, braque = 0, seul = false;
      if (question || sortir) gaz = -1;
      else if (pilote && !pilote.fin) {      // the child drives; near the end the baker parks
        seul = true; gaz = az; braque = -ax; const pts = pilote.pts, f = pts[pts.length - 1]; let n = pilote.i, dm = 1e9; for (let i = pilote.i; i < min(pts.length, pilote.i + 30); i++) { const d = hypot(pts[i][0] - E.x, pts[i][1] - E.z); if (d < dm) { dm = d; n = i; } } pilote.i = n;
        if (hypot(f[0] - E.x, f[1] - E.z) < 9 && dm < 3 && n < pts.length - 1 && abs(angle(atan2(pts[n + 1][0] - pts[n][0], pts[n + 1][1] - pts[n][1]) - E.a)) < 1) { pilote.fin = true; U.bulle('On y est ! Je gare la camionnette.'); }
        if (abs(ax) + abs(az) > .2) attendu = 0; else if ((attendu += dt) > 9 && E.v < .2 && !note) { attendu = -20; U.bulle('Pousse le manche vers le haut pour rouler.'); note = 'aide'; tNote = 5; } }
      if (pilote && pilote.fin && !question && !sortir) {      // the baker drives: along the way, slowly in the bends
        const pts = pilote.pts, der = pts.length - 1; while (pilote.i < der && hypot(pts[pilote.i][0] - E.x, pts[pilote.i][1] - E.z) < 2.7) pilote.i++; const q = pts[pilote.i], da = angle(atan2(q[0] - E.x, q[1] - E.z) - E.a), dFin = hypot(pts[der][0] - E.x, pts[der][1] - E.z) + (der - pilote.i);
        braque = borne(da * 2.4, -1, 1); gaz = az < -.4 ? -1 : 1; vmax = min(vmax, abs(da) > .28 ? 2.4 : 99, max(.7, dFin * .7)); if (pilote.i === der && (dFin < .7 || (q[0] - E.x) * sin(E.a) + (q[1] - E.z) * cos(E.a) < .1)) { arriver(); poser(); return; } }
      const recule = E.v < -.05 || seul && gaz < -.2 && E.v <= .05, [sur, pourquoi] = securite(ici, recule); if (recule) { if (!sur) { E.v = 0; gaz = 0; dire('gens'); } } else { vmax = min(vmax, sur); auVert(pourquoi); if (pourquoi && sur < 1.5 && !question) dire(pourquoi); }
      if (gaz > .2) E.v += (E.v < 0 ? 7 : 2.6 * gaz) * dt; else if (gaz < -.2) E.v -= (E.v > 0 ? 6.5 : seul ? 1.6 : 0) * dt; else E.v -= (E.v > 0 ? 1 : -1) * min(abs(E.v), 1.3 * dt);
      if (!seul) E.v = max(0, E.v); E.v = max(-2, E.v); if (E.v > vmax) E.v = max(vmax, E.v - 9 * dt);
      E.a += braque * 1.35 * borne(E.v / 2.5, -1, 1) * dt; let x = E.x + sin(E.a) * E.v * dt, z = E.z + cos(E.a) * E.v * dt;
      if (seul) {      // the edge of the pavement holds the van on the road and puts it straight again
        const q = ou(x, z); if (q.hors > 0) { const k = q.r.lim / q.d; x = q.x + (x - q.x) * k; z = q.z + (z - q.z) * k; E.v *= max(0, 1 - dt * 2.2); const g = sin(E.a) * q.tx + cos(E.a) * q.tz >= 0 ? 1 : -1, da = angle(atan2(q.tx * g, q.tz * g) - E.a); if (abs(da) < 1.15) E.a += da * min(1, dt * 2.6); if (q.hors > .25 && abs(E.v) > 1) dire('bord'); }
        const d = dehors(x, z); if (d > 0 && d > dehors(E.x, E.z)) { x = E.x; z = E.z; E.v = 0; dire('bout'); } }
      E.x = x; E.z = z; if (sortir && abs(E.v) < .3) descendre();
    }
    if (note && (tNote -= dt) < 0) { note = ''; if (dedans && !question && pilote) U.bulle(tache); }
    lacetV += (angle(E.a - a0) / max(dt, .001) - lacetV) * min(1, dt * 8); van.roues.forEach(q => { q.rotation.x += E.v * dt / .33; }); C.temps(dt, lacetV, E.v); poser();
  }
  return { monter, descendre, dedans: () => dedans, ou: () => [E.x, E.z, E.a], pres: () => !dedans && hypot(m.pos.x - E.x, m.pos.z - E.z) < 4.2, cote: () => { for (const d of [1.9, -1.9]) { const x = E.x - cos(E.a) * d, z = E.z + sin(E.a) * d; if (m.carte.sorte(x, z)) return [x, z]; } return m.carte.proche(E.x, E.z); }, etat: () => ({ dedans, x: E.x, z: E.z, a: E.a, v: E.v, etape, question, pilote: pilote ? { i: pilote.i, n: pilote.pts.length, fin: pilote.fin, vise: pilote.pts[min(pilote.i + 4, pilote.pts.length - 1)] } : null, pivot: !!pivot, note, ici: (q => ({ k: q.r.k, hors: q.hors }))(ou(E.x, E.z)) }), trajet, R, van };
}
